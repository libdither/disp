// Compiles `core/power_kernels.disp` over the verified core and exports:
//   - `core/lean/ExtTree.lean` & `core/lean/ExtLift.lean`
//   - `core/rocq/ExtTree.v`    & `core/rocq/ExtLift.v`
//   - `core/power_kernels.lock.json`
//
// Reuses `KernelTree` and `KernelLift` for all core definitions so `core/kernel.disp`
// and `core/kernel.lock.json` stay completely untouched while Lean 4 & Rocq 9 verify
// the exact compiled binary trees of `H_SUPER .. H_VOPENKA`!
//
// Usage:
//   npx tsx core/export_ext.ts            # generate ExtTree/ExtLift + power_kernels.lock.json
//   npx tsx core/export_ext.ts --check    # fail if generated files are stale

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { getBackend } from "../src/eval/registry.js"
import type { Tree } from "../src/core/tree.js"
import { generateLift } from "./lift.js"

const ROOT = resolve(dirname(new URL(import.meta.url).pathname))
const CORE_FILES = [
  resolve(ROOT, "primitives.disp"),
  resolve(ROOT, "eff.disp"),
  resolve(ROOT, "sym_machine.disp"),
  resolve(ROOT, "kernel.disp"),
]
const POWER_FILE = resolve(ROOT, "power_kernels.disp")
const LEAN_OUT = resolve(ROOT, "lean/ExtTree.lean")
const ROCQ_OUT = resolve(ROOT, "rocq/ExtTree.v")
const LEAN_LIFT_OUT = resolve(ROOT, "lean/ExtLift.lean")
const ROCQ_LIFT_OUT = resolve(ROOT, "rocq/ExtLift.v")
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
    summary: "Predicative super-universe closed under dependent Pi/Sigma/W, SubUniv(A, B), and polymorphism over SuperUniv.",
  },
  {
    name: "H_MAHLO",
    handler: "h_mahlo",
    rankLabel: "PREDICATIVE MAHLO",
    strength: "KPM",
    tier: "unconditional",
    citation: "Setzer 2000, Extending Martin-Löf Type Theory by One Mahlo-Universe",
    summary: "Predicative Mahlo universe reflecting universe operators F : Mahlo → Mahlo with fuel-bounded SubMahlo(F).",
  },
  {
    name: "H_PI3",
    handler: "h_pi3",
    rankLabel: "Π₃-REFLECTING",
    strength: "KP + Π₃-Ref",
    tier: "unconditional",
    citation: "Rathjen 1994/2005, Proof Theory of Reflection & Weakly Compact Universes",
    summary: "Constructive Π₃-reflecting predicative universe strictly above KPM.",
  },
  {
    name: "H_IMPRED",
    handler: "h_impred",
    rankLabel: "IMPREDICATIVE PROP",
    strength: "Z₂ / System Fω",
    tier: "unconditional",
    citation: "Girard 1972; Coquand-Huet 1988, Calculus of Constructions",
    summary: "Impredicative IProp with real dependent Pi formation and polymorphism over IProp; verified unconditionally in Lean/Rocq Prop.",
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
    summary: "Erased classical DNE + ω set-universes; matches Lean 4 / Rocq 9 + Classical Gödel ceiling.",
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
    summary: "Grothendieck universe operator GrothUniv(X) yielding arbitrarily long inaccessible towers.",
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
    summary: "Classical Mahlo universe closed under GrothUniv(X) for every member X.",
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
    summary: "Measurable universe above BigMahlo closed under GrothUniv(X).",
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
    summary: "Woodin universe above MeasUniv closed under GrothUniv(X).",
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
    summary: "Vopěnka universe above WoodinUniv closed under GrothUniv(X).",
  },
]

const session = getBackend("eager").createSession()
const UNUSED_PRIMS = new Set(["select_lazy", "is_succ", "tree_lt"])
const leanId = (name: string): string => name.replace(/\./g, "_")

function extractImplMethods(src: string): Map<string, { params: string[]; rec: boolean }> {
  const out = new Map<string, { params: string[]; rec: boolean }>()
  let curImpl: string | null = null
  let depth = 0
  for (const rawLine of src.split("\n")) {
    const line = rawLine.replace(/\/\/.*$/, "").replace(/"(?:[^"\\]|\\.)*"/g, '""')
    if (!curImpl) {
      const m = /^[ \t]*(?:raw\s+)?impl\s+([A-Za-z_][A-Za-z0-9_]*)\s*\{/.exec(line)
      if (m) {
        curImpl = m[1]!
        depth = 0
      }
    }
    if (curImpl) {
      if (depth === 1) {
        const dm = /^[ \t]*(rec\s+)?([A-Za-z_][A-Za-z0-9_]*)\s*:=\s*(?:\{([^}]*)\}\s*=>)?/.exec(line)
        if (dm) {
          const params = dm[3] ? dm[3].split(",").map(s => s.trim()).filter(Boolean) : []
          out.set(`${curImpl}.${dm[2]!}`, { params, rec: Boolean(dm[1]) })
        }
      }
      for (const ch of line) {
        if (ch === "{") depth++
        else if (ch === "}") depth--
      }
      if (depth <= 0) curImpl = null
    }
  }
  return out
}

type DefEntry = { name: string; lockName: string; tree: Tree }
const coreDefs: DefEntry[] = []
const seenCore = new Set<string>()
const sources: string[] = []
const implMethods = new Map<string, { params: string[]; rec: boolean }>()

for (const filePath of CORE_FILES) {
  const src = readFileSync(filePath, "utf8")
  sources.push(src)
  for (const [k, v] of extractImplMethods(src)) implMethods.set(k, v)
  const isRawCore = filePath !== resolve(ROOT, "kernel.disp")
  const decls = parseProgram(src, filePath, { session, raw: isRawCore })
  for (const d of decls as any[]) {
    if (d.kind === "Def" && d.name && d.tree && (!d.name.includes(".") || implMethods.has(d.name)) && !UNUSED_PRIMS.has(d.name)) {
      const idName = leanId(d.name)
      if (!seenCore.has(idName)) {
        seenCore.add(idName)
        coreDefs.push({ name: idName, lockName: d.name, tree: d.tree })
      }
    }
  }
}

const coreRootPos = coreDefs.findIndex(d => d.name === "check_module_eff")
const coreExported = coreDefs.slice(0, coreRootPos + 1)

const powerSrc = readFileSync(POWER_FILE, "utf8")
sources.push(powerSrc)
const powerDecls = parseProgram(powerSrc, POWER_FILE, { session })
const extDefs: DefEntry[] = []
const extDefMap = new Map<string, Tree>()
const seenExt = new Set<string>()
for (const d of powerDecls as any[]) {
  if (d.kind === "Def" && d.name && d.tree && !d.name.includes(".")) {
    const idName = leanId(d.name)
    if (!seenExt.has(idName)) {
      seenExt.add(idName)
      extDefs.push({ name: idName, lockName: d.name, tree: d.tree })
      extDefMap.set(d.name, d.tree)
    }
  }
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
const depthMemo = new Map<number, number>()
const sizeMemo = new Map<number, number>()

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

function treeDepth(t0: Tree): number {
  const t = forceTree(t0)
  const hit = depthMemo.get(t.id)
  if (hit !== undefined) return hit
  const d = t.tag === "leaf" ? 0 : t.tag === "stem" ? 1 + treeDepth(t.child) : 1 + Math.max(treeDepth(t.left), treeDepth(t.right))
  depthMemo.set(t.id, d)
  return d
}

function treeSize(t0: Tree): number {
  const t = forceTree(t0)
  const hit = sizeMemo.get(t.id)
  if (hit !== undefined) return hit
  const n = t.tag === "leaf" ? 1 : t.tag === "stem" ? 1 + treeSize(t.child) : Math.min(1e9, 1 + treeSize(t.left) + treeSize(t.right))
  sizeMemo.set(t.id, n)
  return n
}

const checkPowerTree = extDefMap.get("check_power")
if (!checkPowerTree) {
  console.error("core/export_ext.ts: check_power not found in core/power_kernels.disp")
  process.exit(1)
}

// Reuse every `KernelTree.t_*` node already exported in `KernelTree` by canonical hash!
const coreTreeRefByHash = new Map<string, string>()
for (const d of coreExported) {
  const h = canonicalHash(d.tree)
  if (!coreTreeRefByHash.has(h)) coreTreeRefByHash.set(h, `KernelTree.t_${d.name}`)
}

const extDefById = new Map<number, string>()
const refCount = new Map<number, number>()
const visited = new Set<number>()
const topoOrder: Tree[] = []

function countRefs(t0: Tree): void {
  const t = forceTree(t0)
  refCount.set(t.id, (refCount.get(t.id) ?? 0) + 1)
  if (visited.has(t.id)) return
  visited.add(t.id)
  if (coreTreeRefByHash.has(canonicalHash(t))) {
    topoOrder.push(t)
    return
  }
  if (t.tag === "stem") countRefs(t.child)
  else if (t.tag === "fork") {
    countRefs(t.left)
    countRefs(t.right)
  }
  topoOrder.push(t)
}

for (const d of extDefs) countRefs(d.tree)
for (const d of extDefs) {
  const id = forceTree(d.tree).id
  if (!extDefById.has(id)) extDefById.set(id, `t_${d.name}`)
}

const dagName = new Map<number, string>()
const dagNodes: Tree[] = []
for (const n of topoOrder) {
  if (n.tag === "leaf") continue
  if (coreTreeRefByHash.has(canonicalHash(n))) continue
  if (extDefById.has(n.id)) continue
  const refs = refCount.get(n.id) ?? 0
  const d = treeDepth(n)
  if (refs >= 2 && d >= 2) {
    dagName.set(n.id, `en${dagNodes.length}`)
    dagNodes.push(n)
  } else if (d >= 20 && d % 12 === 0) {
    dagName.set(n.id, `en${dagNodes.length}`)
    dagNodes.push(n)
  }
}

type Syntax = { leaf: string; stem: (c: string) => string; fork: (l: string, r: string) => string }
const LEAN_SYN: Syntax = { leaf: "Tree.leaf", stem: c => `(Tree.stem ${c})`, fork: (l, r) => `(Tree.fork ${l} ${r})` }
const ROCQ_SYN: Syntax = { leaf: "TLeaf", stem: c => `(TStem ${c})`, fork: (l, r) => `(TFork ${l} ${r})` }

function renderExpr(t0: Tree, syn: Syntax, emitted: Set<number>, isRoot = false): string {
  const t = forceTree(t0)
  const coreRef = coreTreeRefByHash.get(canonicalHash(t))
  if (coreRef) return coreRef
  if (!isRoot && emitted.has(t.id)) {
    const nm = dagName.get(t.id) ?? extDefById.get(t.id)
    if (nm) return nm
  }
  if (t.tag === "leaf") return syn.leaf
  if (t.tag === "stem") return syn.stem(renderExpr(t.child, syn, emitted))
  return syn.fork(renderExpr(t.left, syn, emitted), renderExpr(t.right, syn, emitted))
}

type Item = { name: string; tree: Tree; aliasOf?: string }
const schedule: Item[] = []
const scheduledIds = new Set<number>()

function scheduleDeps(t0: Tree): void {
  const t = forceTree(t0)
  if (scheduledIds.has(t.id)) return
  if (coreTreeRefByHash.has(canonicalHash(t))) return
  if (t.tag === "stem") scheduleDeps(t.child)
  else if (t.tag === "fork") {
    scheduleDeps(t.left)
    scheduleDeps(t.right)
  }
  const dn = dagName.get(t.id)
  if (dn) {
    scheduledIds.add(t.id)
    schedule.push({ name: dn, tree: t })
  }
}

for (const d of extDefs) {
  const t = forceTree(d.tree)
  const coreRef = coreTreeRefByHash.get(canonicalHash(t))
  if (coreRef) {
    schedule.push({ name: `t_${d.name}`, tree: t, aliasOf: coreRef })
    continue
  }
  const canon = extDefById.get(t.id)!
  if (canon !== `t_${d.name}`) {
    schedule.push({ name: `t_${d.name}`, tree: t, aliasOf: canon })
  } else {
    if (t.tag === "stem") scheduleDeps(t.child)
    else if (t.tag === "fork") {
      scheduleDeps(t.left)
      scheduleDeps(t.right)
    }
    scheduledIds.add(t.id)
    schedule.push({ name: `t_${d.name}`, tree: t })
  }
}

const rootSha = canonicalHash(checkPowerTree)

function generateExtLean(): string {
  const lines: string[] = [
    "/-",
    "  AUTO-GENERATED BY `core/export_ext.ts` — DO NOT EDIT BY HAND.",
    "  Source: core/power_kernels.disp (reuses `KernelTree` for all core nodes)",
    `  Root (` + "`check_power = check_eff`" + `) SHA-256: ${rootSha}`,
    `  Extension DAG nodes: ${dagNodes.length} shared bindings, ${extDefs.length} exported defs`,
    "-/",
    "import Tree",
    "import KernelTree",
    "",
    "namespace DispCore",
    "namespace ExtTree",
    "",
  ]
  const emitted = new Set<number>()
  for (const item of schedule) {
    if (item.aliasOf) lines.push(`def ${item.name} : Tree := ${item.aliasOf}`)
    else {
      lines.push(`def ${item.name} : Tree := ${renderExpr(item.tree, LEAN_SYN, emitted, true)}`)
      emitted.add(forceTree(item.tree).id)
    }
  }
  lines.push("", "end ExtTree", "end DispCore", "")
  return lines.join("\n")
}

function generateExtRocq(): string {
  const lines: string[] = [
    "(*",
    "  AUTO-GENERATED BY `core/export_ext.ts` — DO NOT EDIT BY HAND.",
    "  Source: core/power_kernels.disp (reuses `KernelTree` for all core nodes)",
    `  Root (check_power = check_eff) SHA-256: ${rootSha}`,
    `  Extension DAG nodes: ${dagNodes.length} shared bindings, ${extDefs.length} exported defs`,
    "*)",
    "From DispCore Require Import Tree KernelTree.",
    "",
    "Module ExtTree.",
    "",
  ]
  const emitted = new Set<number>()
  for (const item of schedule) {
    if (item.aliasOf) lines.push(`Definition ${item.name} : Tree := ${item.aliasOf}.`)
    else {
      lines.push(`Definition ${item.name} : Tree := ${renderExpr(item.tree, ROCQ_SYN, emitted, true)}.`)
      emitted.add(forceTree(item.tree).id)
    }
  }
  lines.push("", "End ExtTree.", "")
  return lines.join("\n")
}

// Build `nameByHash` across both KernelTree and ExtTree so lifted proofs stay compact
const nameByHash = new Map<string, string>()
for (const d of coreExported) {
  const h = canonicalHash(d.tree)
  if (!nameByHash.has(h) && treeSize(d.tree) > 16) nameByHash.set(h, `KernelTree.t_${d.name}`)
}
for (const item of schedule) {
  const h = canonicalHash(item.tree)
  if (!item.aliasOf && !nameByHash.has(h) && treeSize(item.tree) > 16) nameByHash.set(h, `ExtTree.${item.name}`)
}

const KERNEL_ALWAYS = new Set([
  "test", "triage", "select", "cond_t", "cond_f", "cond", "pair", "and", "or", "not", "wait", "omega", "fix", "succ", "cons",
  "v_conc", "v_sym", "v_call", "Ops_mk_req",
  "eff_pure", "eff_op", "eff_val", "eff_op_val", "eff_op_k", "perform",
  "Eq", "Sigma", "Pi", "Universe", "W", "Pair", "Fn", "Any", "Empty", "sup",
  "ext_ty", "SubUniv", "SubMahlo", "SetUniv", "GrothUniv",
  "ext_pf", "ext_pf0", "ext_pf1", "ext_pf2", "ext_op_close_pf",
])
const KERNEL_CTOR = new Set(["is_leaf", "is_stem", "is_fork", "pair_fst", "pair_snd"])
const EXT_SKIP = new Set([
  "seal", "b_as_apply", "Sigma_h", "Bool", "row_has", "Ty.v_fn", "Ty.is_pred",
  "eff_bind", "peel", "eff_map_op", "handle_prism",
  "h_fail", "handle_ext", "check_power",
])
const REC_ARG: Record<string, number> = {
  stack_caps: 0,
  eff_engine: 1,
  check_module_go: 3,
  strip_ext_list: 0,
  run_full: 0,
}
const EXPLICIT: Record<string, { params: string[]; rec: number | null }> = {
  tree_eq: { params: ["a", "b"], rec: 0 },
  proj_pure: { params: ["op"], rec: null },
  proj_pi:   { params: ["op"], rec: null },
  proj_univ: { params: ["op"], rec: null },
  proj_ind:  { params: ["op"], rec: null },
  proj_w:    { params: ["op"], rec: null },
  h_fail:  { params: ["go", "frame"], rec: null },
  H_PURE:  { params: ["go", "frame"], rec: null },
  H_BASE:  { params: ["go", "frame"], rec: null },
  H_IND:   { params: ["go", "frame"], rec: null },
  H_FULL:  { params: ["go", "frame"], rec: null },
  stack_caps: { params: ["row"], rec: 0 },
  stack_of_row: { params: ["row"], rec: null },
  h_ext_core:  { params: ["go", "frame"], rec: null },
  H_SUPER:     { params: ["go", "frame"], rec: null },
  H_MAHLO:     { params: ["go", "frame"], rec: null },
  H_PI3:       { params: ["go", "frame"], rec: null },
  H_IMPRED:    { params: ["go", "frame"], rec: null },
  H_CLASSICAL: { params: ["go", "frame"], rec: null },
  H_TG:        { params: ["go", "frame"], rec: null },
  H_LC_MAHLO:  { params: ["go", "frame"], rec: null },
  H_MEAS:      { params: ["go", "frame"], rec: null },
  H_WOODIN:    { params: ["go", "frame"], rec: null },
  H_VOPENKA:   { params: ["go", "frame"], rec: null },
}
for (const [fullName, info] of implMethods) {
  const idName = leanId(fullName)
  if (!EXPLICIT[idName]) {
    EXPLICIT[idName] = { params: info.params, rec: info.rec ? (REC_ARG[idName] ?? 0) : null }
  }
}

const preliftedCore = new Set(coreExported.map(d => d.name))
const allDefs = [...coreExported, ...extDefs]

const lift = generateLift({
  defs: allDefs,
  source: sources.join("\n"),
  force: forceTree,
  hash: canonicalHash,
  nameOfHash: h => nameByHash.get(h),
  sha: s => createHash("sha256").update(s).digest("hex"),
  applyNumeral: (f, n) => {
    let t = session.leaf()
    for (let i = 0; i < n; i++) t = session.fork(session.leaf(), t)
    return forceTree(session.apply(f, t, { remaining: 10_000_000 }))
  },
  opts: {
    always: KERNEL_ALWAYS,
    ctor: KERNEL_CTOR,
    skip: EXT_SKIP,
    prelifted: preliftedCore,
    extraLeanImports: ["KernelTree", "KernelLift"],
    extraRocqImports: ["KernelTree", "KernelLift"],
    explicit: EXPLICIT,
    recArg: REC_ARG,
    treeModule: "ExtTree",
    liftModule: "ExtLift",
    namespace: "DispCore",
    rocqLibPkg: "DispCore",
    rocqTreePkg: "DispCore",
    sourceLabel: "core/power_kernels.disp",
  },
})

const stacks: Record<string, Record<string, unknown>> = {}
const handlers: Record<string, string> = {}
for (const spec of POWER_TIERS) {
  const sTree = extDefMap.get(spec.name)
  const hTree = extDefMap.get(spec.handler)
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
  schemaVersion: 2,
  source: "core/power_kernels.disp",
  rootDef: "check_power",
  rootSha256: rootSha,
  handlers,
  stacks,
  sharedDagBindings: dagNodes.length,
  exportedDefs: extDefs.length,
}

const leanContent = generateExtLean()
const rocqContent = generateExtRocq()
const lockContent = JSON.stringify(lockObj, null, 2) + "\n"

if (checkOnly) {
  let ok = true
  for (const [path, expected] of [
    [LEAN_OUT, leanContent],
    [ROCQ_OUT, rocqContent],
    [LEAN_LIFT_OUT, lift.lean],
    [ROCQ_LIFT_OUT, lift.rocq],
    [LOCK_OUT, lockContent],
  ] as const) {
    if (!existsSync(path) || readFileSync(path, "utf8") !== expected) {
      console.error(`core/export_ext.ts --check: stale or missing ${path}`)
      ok = false
    }
  }
  if (!ok) process.exit(1)
  console.log(`core/export_ext.ts --check: OK (check_power sha256=${rootSha.slice(0, 16)}…, ${POWER_TIERS.length} tiers)`)
} else {
  mkdirSync(dirname(LEAN_OUT), { recursive: true })
  mkdirSync(dirname(ROCQ_OUT), { recursive: true })
  writeFileSync(LEAN_OUT, leanContent)
  writeFileSync(ROCQ_OUT, rocqContent)
  writeFileSync(LEAN_LIFT_OUT, lift.lean)
  writeFileSync(ROCQ_LIFT_OUT, lift.rocq)
  writeFileSync(LOCK_OUT, lockContent)
  console.log(
    `core/export_ext.ts: exported ${extDefs.length} ext defs + ${dagNodes.length} shared DAG nodes ` +
    `(${POWER_TIERS.length} tiers, check_power sha256=${rootSha.slice(0, 16)}…)`,
  )
}
