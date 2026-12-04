// Compiles `seed/seed.disp` and exports its exact binary tree(s) as DAG-shared
// Lean 4 (`seed/Lean/SeedTree.lean`), Rocq 9 (`seed/Rocq/SeedTree.v`), and
// content-addressed lockfile (`seed/seed.lock.json`).
//
// Usage:
//   npx tsx seed/export.ts                      # generate SeedTree.{lean,v} + seed.lock.json
//   npx tsx seed/export.ts --check              # CI check: fail if committed files are stale
//   npx tsx seed/export.ts --def seed_check     # target a specific root definition (default: seed_check_module)

import { createHash } from "node:crypto"
import { readFileSync, writeFileSync, existsSync, mkdirSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { getBackend } from "../src/eval/registry.js"
import type { Tree } from "../src/core/tree.js"
import { generateLift } from "./lift.js"

const ROOT = resolve(dirname(new URL(import.meta.url).pathname))
const SEED_DISP = resolve(ROOT, "seed.disp")
const LEAN_OUT = resolve(ROOT, "Lean/SeedTree.lean")
const ROCQ_OUT = resolve(ROOT, "Rocq/SeedTree.v")
const LOCK_OUT = resolve(ROOT, "seed.lock.json")
const LEAN_LIFT_OUT = resolve(ROOT, "Lean/SeedLift.lean")
const ROCQ_LIFT_OUT = resolve(ROOT, "Rocq/SeedLift.v")

const args = process.argv.slice(2)
const checkOnly = args.includes("--check")
const defIdx = args.indexOf("--def")
const targetRoot = defIdx >= 0 && args[defIdx + 1] ? args[defIdx + 1] : "seed_check_module"

// Use the pure TS eager backend so every Tree node has deterministic structural tags (`leaf`/`stem`/`fork`).
const session = getBackend("eager").createSession()
const src = readFileSync(SEED_DISP, "utf8")
const decls = parseProgram(src, SEED_DISP, { session })

type DefEntry = { name: string; tree: Tree }
const defs: DefEntry[] = []
for (const d of decls as any[]) {
  if (d.kind === "Def" && d.name && d.tree) {
    defs.push({ name: d.name, tree: d.tree })
  }
}

const targetDef = defs.find(d => d.name === targetRoot)
if (!targetDef) {
  console.error(`seed/export.ts: definition '${targetRoot}' not found in seed/seed.disp`)
  process.exit(1)
}

// Force any suspended node (`susp`) into a pure `leaf | stem | fork` normal-form tree.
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

// Structural canonical hash & depth memoized by arena id.
const hashMemo = new Map<number, string>()
const depthMemo = new Map<number, number>()

function canonicalHash(t0: Tree): string {
  const t = forceTree(t0)
  const hit = hashMemo.get(t.id)
  if (hit) return hit
  let h: string
  if (t.tag === "leaf") {
    h = createHash("sha256").update("L").digest("hex")
  } else if (t.tag === "stem") {
    h = createHash("sha256").update("S:").update(canonicalHash(t.child)).digest("hex")
  } else {
    h = createHash("sha256")
      .update("F:")
      .update(canonicalHash(t.left))
      .update(":")
      .update(canonicalHash(t.right))
      .digest("hex")
  }
  hashMemo.set(t.id, h)
  return h
}

function treeDepth(t0: Tree): number {
  const t = forceTree(t0)
  const hit = depthMemo.get(t.id)
  if (hit !== undefined) return hit
  const d =
    t.tag === "leaf" ? 0 :
    t.tag === "stem" ? 1 + treeDepth(t.child) :
    1 + Math.max(treeDepth(t.left), treeDepth(t.right))
  depthMemo.set(t.id, d)
  return d
}

// Collect the reachable DAG from all exported definitions in `seed.disp` (up through targetRoot).
const targetPos = defs.findIndex(d => d.name === targetRoot)
const exportedDefs = defs.slice(0, targetPos + 1)

// Assign canonical names (`t_<name>`) to the first top-level definition with each tree id,
// and topological DAG ids (`d0`, `d1`, ...) to shared/large internal subtrees.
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

// Decide which internal nodes get their own shared DAG binding (`d_0`, `d_1`, ...):
//   - Never bind `leaf` or `stem leaf` (tiny constants kept inline for crisp pattern matching)
//   - Bind any shared node (`rc >= 2` and depth >= 2) OR every 6th depth stratum to cap expression nesting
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

// Emit a tree expression referencing any already-bound `dagName` or previously emitted `t_<def>`.
type Syntax = { leaf: string; stem: string; fork: string }
const LEAN_SYN: Syntax = { leaf: "Tree.leaf", stem: "Tree.stem", fork: "Tree.fork" }
const ROCQ_SYN: Syntax = { leaf: "TLeaf", stem: "TStem", fork: "TFork" }

function renderExpr(t0: Tree, syn: Syntax, emitted: Set<number>, isRoot: boolean): string {
  const t = forceTree(t0)
  if (!isRoot) {
    if (emitted.has(t.id)) {
      const dn = dagName.get(t.id) ?? defById.get(t.id)
      if (dn) return dn
    }
  }
  if (t.tag === "leaf") return syn.leaf
  if (t.tag === "stem") {
    const c = renderExpr(t.child, syn, emitted, false)
    const wrapped = c.includes(" ") ? `(${c})` : c
    return `${syn.stem} ${wrapped}`
  }
  const l = renderExpr(t.left, syn, emitted, false)
  const r = renderExpr(t.right, syn, emitted, false)
  const wl = l.includes(" ") ? `(${l})` : l
  const wr = r.includes(" ") ? `(${r})` : r
  return `${syn.fork} ${wl} ${wr}`
}

// Compute a clean interleaved topological emission schedule:
// Emit each DAG node right before it is first needed, and each `t_<name>` in source order.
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
    if (t.tag === "stem") {
      ensureDeps(t.child, false)
    } else if (t.tag === "fork") {
      ensureDeps(t.left, false)
      ensureDeps(t.right, false)
    }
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
    if (canon && emitted.has(t.id)) {
      items.push({ name: myName, tree: t, aliasOf: canon, isExport: true })
    } else {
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
    "  AUTO-GENERATED BY `seed/export.ts` — DO NOT EDIT BY HAND.",
    `  Source: seed/seed.disp (root: ${targetRoot})`,
    `  Root SHA-256: ${rootHash}`,
    `  Reachable unique DAG nodes: ${uniqueNodeCount} (${dagNodes.length} shared internal bindings, ${exportedDefs.length} exported defs)`,
    "-/",
    "import Tree",
    "",
    "namespace DispSeed",
    "namespace SeedTree",
    "",
    `def seedHash : String := "${rootHash}"`,
    `def seedRootName : String := "${targetRoot}"`,
    "",
  ]
  const emitted = new Set<number>()
  for (const item of schedule) {
    if (item.aliasOf) {
      lines.push(`def ${item.name} : Tree := ${item.aliasOf}`)
    } else {
      const expr = renderExpr(item.tree, LEAN_SYN, emitted, true)
      lines.push(`def ${item.name} : Tree := ${expr}`)
      emitted.add(forceTree(item.tree).id)
    }
  }
  lines.push("")
  lines.push(`def t_seed_T0 : Tree := t_${targetRoot}`)
  lines.push("")
  lines.push("end SeedTree")
  lines.push("end DispSeed")
  lines.push("")
  return lines.join("\n")
}

function generateRocq(): string {
  const lines: string[] = [
    "(*",
    "  AUTO-GENERATED BY `seed/export.ts` — DO NOT EDIT BY HAND.",
    `  Source: seed/seed.disp (root: ${targetRoot})`,
    `  Root SHA-256: ${rootHash}`,
    `  Reachable unique DAG nodes: ${uniqueNodeCount} (${dagNodes.length} shared internal bindings, ${exportedDefs.length} exported defs)`,
    "*)",
    "From DispSeed Require Import Tree.",
    "",
    "Module SeedTree.",
    "",
  ]
  const emitted = new Set<number>()
  for (const item of schedule) {
    if (item.aliasOf) {
      lines.push(`Definition ${item.name} : Tree := ${item.aliasOf}.`)
    } else {
      const expr = renderExpr(item.tree, ROCQ_SYN, emitted, true)
      lines.push(`Definition ${item.name} : Tree := ${expr}.`)
      emitted.add(forceTree(item.tree).id)
    }
  }
  lines.push("")
  lines.push(`Definition t_seed_T0 : Tree := t_${targetRoot}.`)
  lines.push("")
  lines.push("End SeedTree.")
  lines.push("")
  return lines.join("\n")
}

function generateLock(): string {
  const defHashes: Record<string, string> = {}
  for (const d of exportedDefs) {
    defHashes[d.name] = canonicalHash(d.tree)
  }
  return JSON.stringify(
    {
      source: "seed/seed.disp",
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
// Small trees are data (tags, numbers, booleans): the models print those structurally.
for (const item of schedule) if (!item.aliasOf && treeSize(item.tree) > 16) nameByHash.set(canonicalHash(item.tree), item.name)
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
    if (!existsSync(path)) {
      console.error(`seed/export.ts --check: missing ${path}`)
      ok = false
    } else {
      const actual = readFileSync(path, "utf8")
      if (actual !== expected) {
        console.error(`seed/export.ts --check: stale ${path} — re-run 'npx tsx seed/export.ts'`)
        ok = false
      }
    }
  }
  if (!ok) process.exit(1)
  console.log(`seed/export.ts --check: OK (${targetRoot} sha256=${rootHash.slice(0, 16)}…, ${uniqueNodeCount} unique DAG nodes)`)
} else {
  mkdirSync(dirname(LEAN_OUT), { recursive: true })
  mkdirSync(dirname(ROCQ_OUT), { recursive: true })
  writeFileSync(LEAN_OUT, leanContent)
  writeFileSync(ROCQ_OUT, rocqContent)
  writeFileSync(LOCK_OUT, lockContent)
  writeFileSync(LEAN_LIFT_OUT, lift.lean)
  writeFileSync(ROCQ_LIFT_OUT, lift.rocq)
  console.log(
    `seed/export.ts: exported ${exportedDefs.length} defs + ${dagNodes.length} shared DAG nodes ` +
    `(${uniqueNodeCount} unique nodes, ${targetRoot} sha256=${rootHash.slice(0, 16)}…)`,
  )
}
