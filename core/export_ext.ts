// Compiles `core/power_kernels.disp` and writes/checks `core/power_kernels.lock.json`,
// pinning the canonical content-addressed SHA-256 of every power-hierarchy handler stack
// (`H_SUPER` .. `H_VOPENKA`) and `check_power` alongside its proof-theoretic metadata.
//
// Usage:
//   npx tsx core/export_ext.ts          # write core/power_kernels.lock.json
//   npx tsx core/export_ext.ts --check  # fail if lockfile is stale

import { createHash } from "node:crypto"
import { existsSync, readFileSync, writeFileSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { getBackend } from "../src/eval/registry.js"
import type { Tree } from "../src/core/tree.js"

const ROOT = resolve(dirname(new URL(import.meta.url).pathname))
const POWER_FILE = resolve(ROOT, "power_kernels.disp")
const LOCK_OUT = resolve(ROOT, "power_kernels.lock.json")
const checkOnly = process.argv.includes("--check")

export interface PowerTierSpec {
  name: string
  handler: string
  rankLabel: string
  strength: string
  tier: "unconditional" | "relative"
  axiom?: string
  axiomLabel?: string
  modelInterface?: string
  citation: string
  summary: string
}

export const POWER_TIERS: PowerTierSpec[] = [
  {
    name: "H_SUPER",
    handler: "h_super",
    rankLabel: "SUPER-UNIVERSE",
    strength: "MLS (> Γ₀)",
    tier: "unconditional",
    citation: "Palmgren 1998, On Universes in Type Theory",
    summary: "Predicative super-universe closed under universe operator SubUniv(A, B) above all Type_k.",
  },
  {
    name: "H_MAHLO",
    handler: "h_mahlo",
    rankLabel: "PREDICATIVE MAHLO",
    strength: "KPM",
    tier: "unconditional",
    citation: "Setzer 2000, Extending Martin-Löf Type Theory by One Mahlo-Universe",
    summary: "Predicative Mahlo universe reflecting universe operators F : Mahlo → Mahlo (still below Z₂).",
  },
  {
    name: "H_PI3",
    handler: "h_pi3",
    rankLabel: "Π₃-REFLECTING",
    strength: "KP + Π₃-Ref",
    tier: "unconditional",
    citation: "Rathjen 1994/2005, Proof Theory of Reflection & Weakly Compact Universes",
    summary: "Constructive weakly-compact / Π₃-reflecting predicative universe strictly above KPM.",
  },
  {
    name: "H_IMPRED",
    handler: "h_impred",
    rankLabel: "IMPREDICATIVE PROP",
    strength: "Z₂ / System Fω",
    tier: "unconditional",
    citation: "Girard 1972; Coquand-Huet 1988, Calculus of Constructions",
    summary: "Impredicative IProp (quantifying over IProp / Pi3Univ lands in IProp); still verified unconditionally in Lean/Rocq Prop.",
  },
  {
    name: "H_CLASSICAL",
    handler: "h_classical",
    rankLabel: "CLASSICAL ω-UNIV",
    strength: "ZFC + {Iₙ}ₙ<ω",
    tier: "relative",
    axiom: "κ_ω",
    axiomLabel: "κ_ω (inaccessible above ω inaccessibles)",
    modelInterface: "OmegaInaccModel",
    citation: "Werner 1997; Carneiro 2019, The Type Theory of Lean",
    summary: "Erased classical LEM/Choice + ω set-universes; matches Lean 4 / Rocq 9 + Classical Gödel ceiling.",
  },
  {
    name: "H_TG",
    handler: "h_tg",
    rankLabel: "TARSKI-GROTHENDIECK",
    strength: "ZFC + Unbounded Inaccessibles (TG)",
    tier: "relative",
    axiom: "TG",
    axiomLabel: "TG (unbounded inaccessible cardinals)",
    modelInterface: "TGModel",
    citation: "Tarski 1938; Grothendieck SGA 4; Petrowitsch 2026 (arXiv:2612.10708)",
    summary: "Grothendieck universe operator GrothUniv(X) yielding arbitrarily long inaccessible towers for elementary ∞-toposes.",
  },
  {
    name: "H_LC_MAHLO",
    handler: "h_lc_mahlo",
    rankLabel: "CLASSICAL MAHLO",
    strength: "ZFC + Mahlo",
    tier: "relative",
    axiom: "Mahlo",
    axiomLabel: "Mahlo (classical Mahlo cardinal)",
    modelInterface: "ClassicalMahloModel",
    citation: "Mahlo 1911; Kanamori 2003, The Higher Infinite",
    summary: "Classical Mahlo universe closed under taking GrothUniv(X) for every member X (stationary reflection).",
  },
  {
    name: "H_MEAS",
    handler: "h_meas",
    rankLabel: "MEASURABLE",
    strength: "ZFC + Measurable",
    tier: "relative",
    axiom: "Meas",
    axiomLabel: "Meas (measurable cardinal)",
    modelInterface: "MeasurableModel",
    citation: "Ulam 1930; Scott 1961; Kanamori 2003, The Higher Infinite",
    summary: "Universe with κ-complete non-principal ultrafilter / elementary embedding above BigMahlo.",
  },
  {
    name: "H_WOODIN",
    handler: "h_woodin",
    rankLabel: "WOODIN",
    strength: "ZFC + Woodin",
    tier: "relative",
    axiom: "Woodin",
    axiomLabel: "Woodin (Woodin cardinal)",
    modelInterface: "WoodinModel",
    citation: "Woodin 1988; Martin-Steel 1989, Projective Determinacy",
    summary: "Woodin universe reflecting δ-strong embeddings above MeasUniv.",
  },
  {
    name: "H_VOPENKA",
    handler: "h_vopenka",
    rankLabel: "VOPĚNKA'S PRINCIPLE",
    strength: "ZFC + VP",
    tier: "relative",
    axiom: "VP",
    axiomLabel: "VP (Vopěnka's Principle)",
    modelInterface: "VopenkaModel",
    citation: "Vopěnka; Adámek-Rosický 1994, Locally Presentable & Accessible Categories",
    summary: "Every proper class of structures admits a non-identity elementary embedding (categorical reflection apex).",
  },
]

const session = getBackend("eager").createSession()
const src = readFileSync(POWER_FILE, "utf8")
const decls = parseProgram(src, POWER_FILE, { session })

const defs = new Map<string, Tree>()
for (const d of decls as any[]) {
  if (d.kind === "Def" && d.name && d.tree) defs.set(d.name, d.tree)
}

function forceTree(t: Tree): Tree {
  if (t.tag === "susp") {
    if (!t.forced) {
      const f = session.classify!(t)
      if (f.tag === "leaf") return { tag: "leaf", id: t.id }
      if (f.tag === "stem") return { tag: "stem", child: forceTree(f.child as Tree), id: t.id }
      return { tag: "fork", left: forceTree(f.left as Tree), right: forceTree(f.right as Tree), id: t.id }
    }
    return forceTree(t.forced)
  }
  return t
}

const hashMemo = new Map<number, string>()
function canonicalHash(t0: Tree): string {
  const t = forceTree(t0)
  const hit = hashMemo.get(t.id)
  if (hit) return hit
  let h: string
  if (t.tag === "leaf") h = createHash("sha256").update("L").digest("hex")
  else if (t.tag === "stem") h = createHash("sha256").update("S:").update(canonicalHash(t.child)).digest("hex")
  else h = createHash("sha256").update("F:").update(canonicalHash(t.left)).update(":").update(canonicalHash(t.right)).digest("hex")
  hashMemo.set(t.id, h)
  return h
}

const checkPowerTree = defs.get("check_power")
if (!checkPowerTree) {
  console.error("core/export_ext.ts: check_power not found in core/power_kernels.disp")
  process.exit(1)
}

const stacks: Record<string, Record<string, unknown>> = {}
const handlers: Record<string, string> = {}
for (const spec of POWER_TIERS) {
  const sTree = defs.get(spec.name)
  const hTree = defs.get(spec.handler)
  if (!sTree || !hTree) {
    console.error(`core/export_ext.ts: missing ${spec.name} or ${spec.handler}`)
    process.exit(1)
  }
  handlers[spec.handler] = canonicalHash(hTree)
  stacks[spec.name] = {
    sha256: canonicalHash(sTree),
    handler: spec.handler,
    rankLabel: spec.rankLabel,
    strength: spec.strength,
    tier: spec.tier,
    ...(spec.axiom ? { axiom: spec.axiom, axiomLabel: spec.axiomLabel, modelInterface: spec.modelInterface } : {}),
    citation: spec.citation,
    summary: spec.summary,
  }
}

const lockObj = {
  schemaVersion: 1,
  source: "core/power_kernels.disp",
  rootDef: "check_power",
  rootSha256: canonicalHash(checkPowerTree),
  handlers,
  stacks,
}

const lockContent = JSON.stringify(lockObj, null, 2) + "\n"

if (checkOnly) {
  if (!existsSync(LOCK_OUT) || readFileSync(LOCK_OUT, "utf8") !== lockContent) {
    console.error(`core/export_ext.ts --check: stale or missing ${LOCK_OUT}`)
    process.exit(1)
  }
  console.log(`core/export_ext.ts --check: OK (check_power sha256=${lockObj.rootSha256.slice(0, 16)}…, ${POWER_TIERS.length} tiers)`)
} else {
  writeFileSync(LOCK_OUT, lockContent)
  console.log(`core/export_ext.ts: wrote ${LOCK_OUT} (${POWER_TIERS.length} power tiers, check_power sha256=${lockObj.rootSha256.slice(0, 16)}…)`)
}
