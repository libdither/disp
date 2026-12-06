// Compiles `lib_new/B.disp` and exports its exact binary tree(s) as DAG-shared
// Lean 4 (`lib_new/Lean/BTree.lean`, `BLift.lean`), Rocq 9 (`lib_new/Rocq/BTree.v`, `BLift.v`),
// and content-addressed lockfile (`lib_new/B.lock.json`).
//
// Usage:
//   npx tsx lib_new/export.ts          # generate BTree/BLift + B.lock.json
//   npx tsx lib_new/export.ts --check  # fail if generated files are stale

import { createHash } from "node:crypto"
import { readFileSync, writeFileSync, existsSync, mkdirSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { getBackend } from "../src/eval/registry.js"
import type { Tree } from "../src/core/tree.js"
import { generateLift } from "../seed/lift.js"

const ROOT = resolve(dirname(new URL(import.meta.url).pathname))
const B_DISP = resolve(ROOT, "B.disp")
const LEAN_OUT = resolve(ROOT, "Lean/BTree.lean")
const ROCQ_OUT = resolve(ROOT, "Rocq/BTree.v")
const LOCK_OUT = resolve(ROOT, "B.lock.json")
const LEAN_LIFT_OUT = resolve(ROOT, "Lean/BLift.lean")
const ROCQ_LIFT_OUT = resolve(ROOT, "Rocq/BLift.v")

const args = process.argv.slice(2)
const checkOnly = args.includes("--check")
const defIdx = args.indexOf("--def")
const targetRoot = defIdx >= 0 && args[defIdx + 1] ? args[defIdx + 1] : "b_check_module"

const session = getBackend("eager").createSession()
const src = readFileSync(B_DISP, "utf8")
const decls = parseProgram(src, B_DISP, { session })

type DefEntry = { name: string; tree: Tree }
const defs: DefEntry[] = []
for (const d of decls as any[]) {
  if (d.kind === "Def" && d.name && d.tree) defs.push({ name: d.name, tree: d.tree })
}

const targetDef = defs.find(d => d.name === targetRoot)
if (!targetDef) {
  console.error(`lib_new/export.ts: definition '${targetRoot}' not found in lib_new/B.disp`)
  process.exit(1)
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

const targetPos = defs.findIndex(d => d.name === targetRoot)
const exportedDefs = defs.slice(0, targetPos + 1)

const defById = new Map<number, string>()
const refCount = new Map<number, number>()
const visited = new Set<number>()
const topoOrder: Tree[] = []

function countRefs(t0: Tree): void {
  const t = forceTree(t0)
  refCount.set(t.id, (refCount.get(t.id) ?? 0) + 1)
  if (visited.has(t.id)) return
  visited.add(t.id)
  if (t.tag === "stem") countRefs(t.child)
  else if (t.tag === "fork") {
    countRefs(t.left)
    countRefs(t.right)
  }
  topoOrder.push(t)
}

for (const d of exportedDefs) {
  const t = forceTree(d.tree)
  if (t.tag !== "leaf" && !(t.tag === "stem" && forceTree(t.child).tag === "leaf")) {
    if (!defById.has(t.id)) defById.set(t.id, `t_${d.name}`)
  }
  countRefs(t)
}

const dagName = new Map<number, string>()
const dagNodes: { name: string; tree: Tree }[] = []
let dagCounter = 0
for (const node of topoOrder) {
  if (node.tag === "leaf") continue
  if (node.tag === "stem" && forceTree(node.child).tag === "leaf") continue
  if (defById.has(node.id)) continue
  const rc = refCount.get(node.id) ?? 0
  const dp = treeDepth(node)
  if ((rc >= 2 && dp >= 2) || (dp >= 6 && dp % 6 === 0)) {
    const nm = `d_${dagCounter++}`
    dagName.set(node.id, nm)
    dagNodes.push({ name: nm, tree: node })
  }
}

type Syntax = { leaf: string; stem: string; fork: string }
const LEAN_SYN: Syntax = { leaf: "Tree.leaf", stem: "Tree.stem", fork: "Tree.fork" }
const ROCQ_SYN: Syntax = { leaf: "TLeaf", stem: "TStem", fork: "TFork" }

function renderExpr(t0: Tree, syn: Syntax, emitted: Set<number>, isRoot: boolean): string {
  const t = forceTree(t0)
  if (!isRoot && emitted.has(t.id)) {
    const dn = dagName.get(t.id) ?? defById.get(t.id)
    if (dn) return dn
  }
  if (t.tag === "leaf") return syn.leaf
  if (t.tag === "stem") {
    const c = renderExpr(t.child, syn, emitted, false)
    return `${syn.stem} ${c.includes(" ") ? `(${c})` : c}`
  }
  const l = renderExpr(t.left, syn, emitted, false)
  const r = renderExpr(t.right, syn, emitted, false)
  return `${syn.fork} ${l.includes(" ") ? `(${l})` : l} ${r.includes(" ") ? `(${r})` : r}`
}

type EmitItem = { name: string; tree: Tree; aliasOf?: string; isExport: boolean }
function buildEmitSchedule(): EmitItem[] {
  const items: EmitItem[] = []
  const emitted = new Set<number>()
  const active = new Set<number>()
  function ensureDeps(t0: Tree, skipSelf: boolean): void {
    const t = forceTree(t0)
    if (!skipSelf && emitted.has(t.id)) return
    if (active.has(t.id)) return
    active.add(t.id)
    if (t.tag === "stem") ensureDeps(t.child, false)
    else if (t.tag === "fork") { ensureDeps(t.left, false); ensureDeps(t.right, false) }
    active.delete(t.id)
    if (!skipSelf && dagName.has(t.id) && !emitted.has(t.id)) {
      items.push({ name: dagName.get(t.id)!, tree: t, isExport: false })
      emitted.add(t.id)
    }
  }
  for (const d of exportedDefs) {
    const t = forceTree(d.tree)
    const canon = defById.get(t.id)
    const myName = `t_${d.name}`
    if (canon && emitted.has(t.id)) items.push({ name: myName, tree: t, aliasOf: canon, isExport: true })
    else {
      ensureDeps(t, true)
      items.push({ name: myName, tree: t, isExport: true })
      if (canon) emitted.add(t.id)
    }
  }
  return items
}

const schedule = buildEmitSchedule()
const rootHash = canonicalHash(targetDef.tree)
const uniqueNodeCount = visited.size

function generateLean(): string {
  const lines: string[] = [
    "/-",
    "  AUTO-GENERATED BY `lib_new/export.ts` — DO NOT EDIT BY HAND.",
    `  Source: lib_new/B.disp (root: ${targetRoot})`,
    `  Root SHA-256: ${rootHash}`,
    `  Reachable unique DAG nodes: ${uniqueNodeCount} (${dagNodes.length} shared internal bindings, ${exportedDefs.length} exported defs)`,
    "-/",
    "import Tree",
    "",
    "namespace DispSeed",
    "namespace BTree",
    "",
    `def bHash : String := "${rootHash}"`,
    `def bRootName : String := "${targetRoot}"`,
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
  lines.push("", `def t_B : Tree := t_${targetRoot}`, "", "end BTree", "end DispSeed", "")
  return lines.join("\n")
}

function generateRocq(): string {
  const lines: string[] = [
    "(*",
    "  AUTO-GENERATED BY `lib_new/export.ts` — DO NOT EDIT BY HAND.",
    `  Source: lib_new/B.disp (root: ${targetRoot})`,
    `  Root SHA-256: ${rootHash}`,
    `  Reachable unique DAG nodes: ${uniqueNodeCount} (${dagNodes.length} shared internal bindings, ${exportedDefs.length} exported defs)`,
    "*)",
    "From DispSeed Require Import Tree.",
    "",
    "Module BTree.",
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
  lines.push("", `Definition t_B : Tree := t_${targetRoot}.`, "", "End BTree.", "")
  return lines.join("\n")
}

function generateLock(): string {
  const defHashes: Record<string, string> = {}
  for (const d of exportedDefs) defHashes[d.name] = canonicalHash(d.tree)
  return JSON.stringify(
    {
      source: "lib_new/B.disp",
      root: targetRoot,
      rootSha256: rootHash,
      uniqueNodes: uniqueNodeCount,
      sharedDagBindings: dagNodes.length,
      exportedDefs: exportedDefs.length,
      defs: defHashes,
    },
    null,
    2,
  ) + "\n"
}

const leanContent = generateLean()
const rocqContent = generateRocq()
const lockContent = generateLock()

const nameByHash = new Map<string, string>()
const sizeMemo = new Map<number, number>()
function treeSize(t0: Tree): number {
  const t = forceTree(t0)
  const hit = sizeMemo.get(t.id)
  if (hit !== undefined) return hit
  const n = t.tag === "leaf" ? 1 : t.tag === "stem" ? 1 + treeSize(t.child) : Math.min(1e9, 1 + treeSize(t.left) + treeSize(t.right))
  sizeMemo.set(t.id, n)
  return n
}
for (const item of schedule) if (!item.aliasOf && treeSize(item.tree) > 16) nameByHash.set(canonicalHash(item.tree), item.name)

const B_ALWAYS = new Set([
  "test", "triage", "select", "cond_t", "cond_f", "cond", "pair", "and", "or", "not", "wait", "omega", "fix", "succ", "cons",
  "v_conc", "v_sym", "v_call",
  "TEq", "TSigma", "TPi", "TUniv", "TPair", "TFn", "TAny", "TEmpty",
  "LSubst", "LEq", "LPred", "LSigma", "LPi", "LRec", "LUniv", "LAbs", "LMemo",
  "FTo", "FRes", "FS", "MDone", "MRun",
  "RRun", "RChk", "RRet", "RInv",
  "KRet", "KRun", "KChk", "KPi", "KRes", "KSplit", "KTrue", "KChkTy",
])
const B_CTOR = new Set(["is_leaf", "is_stem", "is_fork", "pair_fst", "pair_snd"])
const B_SKIP = new Set(["b_as_apply", "TBool"])
const B_EXPLICIT: Record<string, { params: string[]; rec: number | null }> = {
  tree_eq: { params: ["a", "b"], rec: 0 },
}
const B_REC_ARG: Record<string, number> = { b_check_module: 2 }

const lift = generateLift({
  defs: exportedDefs,
  source: src,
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
    always: B_ALWAYS,
    ctor: B_CTOR,
    skip: B_SKIP,
    explicit: B_EXPLICIT,
    recArg: B_REC_ARG,
    treeModule: "BTree",
    liftModule: "BLift",
    namespace: "DispSeed",
    rocqLibPkg: "DispSeed",
    rocqTreePkg: "DispSeed",
    sourceLabel: "lib_new/B.disp",
  },
})

if (checkOnly) {
  let ok = true
  for (const [path, expected] of [
    [LEAN_OUT, leanContent],
    [ROCQ_OUT, rocqContent],
    [LOCK_OUT, lockContent],
    [LEAN_LIFT_OUT, lift.lean],
    [ROCQ_LIFT_OUT, lift.rocq],
  ] as const) {
    if (!existsSync(path) || readFileSync(path, "utf8") !== expected) {
      console.error(`lib_new/export.ts --check: stale or missing ${path}`)
      ok = false
    }
  }
  if (!ok) process.exit(1)
  console.log(`lib_new/export.ts --check: OK (${targetRoot} sha256=${rootHash.slice(0, 16)}…, ${uniqueNodeCount} unique DAG nodes)`)
} else {
  mkdirSync(dirname(LEAN_OUT), { recursive: true })
  mkdirSync(dirname(ROCQ_OUT), { recursive: true })
  writeFileSync(LEAN_OUT, leanContent)
  writeFileSync(ROCQ_OUT, rocqContent)
  writeFileSync(LOCK_OUT, lockContent)
  writeFileSync(LEAN_LIFT_OUT, lift.lean)
  writeFileSync(ROCQ_LIFT_OUT, lift.rocq)
  console.log(
    `lib_new/export.ts: exported ${exportedDefs.length} defs + ${dagNodes.length} shared DAG nodes ` +
    `(${uniqueNodeCount} unique nodes, ${targetRoot} sha256=${rootHash.slice(0, 16)}…)`,
  )
}
