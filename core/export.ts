// Compiles the segmented verified core:
//   `core/primitives.disp` + `core/eff.disp` + `core/sym_machine.disp` + `core/kernel.disp`
// and exports the exact binary trees of `check_module_eff` (plus every pinned handler layer
// `h_fail`/`h_pure`/`h_pi`/`h_univ`/`h_ind`/`h_w` and composed stack `H_PURE`/`H_BASE`/`H_IND`/`H_FULL`)
// as DAG-shared Lean 4 (`core/lean/KernelTree.lean`, `KernelLift.lean`), Rocq 9
// (`core/rocq/KernelTree.v`, `KernelLift.v`), and content-addressed lockfile (`core/kernel.lock.json`).
//
// Usage:
//   npx tsx core/export.ts            # generate KernelTree/KernelLift + kernel.lock.json
//   npx tsx core/export.ts --check    # fail if generated files are stale
//   npx tsx core/export.ts --no-lift  # export KernelTree + kernel.lock.json only

import { createHash } from "node:crypto"
import { readFileSync, writeFileSync, existsSync, mkdirSync } from "node:fs"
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
const LEAN_OUT = resolve(ROOT, "lean/KernelTree.lean")
const ROCQ_OUT = resolve(ROOT, "rocq/KernelTree.v")
const LOCK_OUT = resolve(ROOT, "kernel.lock.json")
const LEAN_LIFT_OUT = resolve(ROOT, "lean/KernelLift.lean")
const ROCQ_LIFT_OUT = resolve(ROOT, "rocq/KernelLift.v")

const args = process.argv.slice(2)
const checkOnly = args.includes("--check")
const skipLift = args.includes("--no-lift")
const defIdx = args.indexOf("--def")
const targetRoot = defIdx >= 0 && args[defIdx + 1] ? args[defIdx + 1] : "check_module_eff"

const session = getBackend("eager").createSession()
const UNUSED_PRIMS = new Set(["select_lazy", "is_succ", "tree_lt"])

const leanId = (name: string): string => name.replace(/\./g, "_")

/// Extract `Type.method` declarations inside `impl Type { ... }` blocks for exporting & lifting.
function extractImplMethods(src: string): Map<string, { params: string[]; rec: boolean }> {
  const out = new Map<string, { params: string[]; rec: boolean }>()
  let curImpl: string | null = null
  let depth = 0
  for (const rawLine of src.split("\n")) {
    const line = rawLine.replace(/\/\/.*$/, "").replace(/"(?:[^"\\]|\\.)*"/g, '""')
    if (!curImpl) {
      const m = /^[ \t]*impl\s+([A-Za-z_][A-Za-z0-9_]*)\s*\{/.exec(line)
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
const defs: DefEntry[] = []
const seenNames = new Set<string>()
const sources: string[] = []
const implMethods = new Map<string, { params: string[]; rec: boolean }>()

for (const filePath of CORE_FILES) {
  const src = readFileSync(filePath, "utf8")
  sources.push(src)
  for (const [k, v] of extractImplMethods(src)) implMethods.set(k, v)
  const decls = parseProgram(src, filePath, { session })
  for (const d of decls as any[]) {
    if (d.kind === "Def" && d.name && d.tree && (!d.name.includes(".") || implMethods.has(d.name)) && !UNUSED_PRIMS.has(d.name)) {
      const idName = leanId(d.name)
      if (!seenNames.has(idName)) {
        seenNames.add(idName)
        defs.push({ name: idName, lockName: d.name, tree: d.tree })
      }
    }
  }
}

const targetDef = defs.find(d => d.name === targetRoot)
if (!targetDef) {
  console.error(`core/export.ts: definition '${targetRoot}' not found in core/`)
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

for (const d of exportedDefs) countRefs(d.tree)
for (const d of exportedDefs) {
  const id = forceTree(d.tree).id
  if (!defById.has(id)) defById.set(id, `t_${d.name}`)
}

const uniqueNodeCount = visited.size
const rootHash = canonicalHash(targetDef.tree)

const dagName = new Map<number, string>()
const dagNodes: Tree[] = []
for (const n of topoOrder) {
  if (n.tag === "leaf") continue
  if (defById.has(n.id)) continue
  const refs = refCount.get(n.id) ?? 0
  const d = treeDepth(n)
  if (refs >= 2 && d >= 2) {
    dagName.set(n.id, `n${dagNodes.length}`)
    dagNodes.push(n)
  } else if (d >= 20 && d % 12 === 0) {
    dagName.set(n.id, `n${dagNodes.length}`)
    dagNodes.push(n)
  }
}

const nameOf = (id: number): string | undefined => dagName.get(id) ?? defById.get(id)

type Syntax = { leaf: string; stem: (c: string) => string; fork: (l: string, r: string) => string }
const LEAN_SYN: Syntax = { leaf: "Tree.leaf", stem: c => `(Tree.stem ${c})`, fork: (l, r) => `(Tree.fork ${l} ${r})` }
const ROCQ_SYN: Syntax = { leaf: "TLeaf", stem: c => `(TStem ${c})`, fork: (l, r) => `(TFork ${l} ${r})` }

function renderExpr(t0: Tree, syn: Syntax, emitted: Set<number>, isRoot = false): string {
  const t = forceTree(t0)
  if (!isRoot && emitted.has(t.id)) {
    const nm = nameOf(t.id)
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

for (const d of exportedDefs) {
  const t = forceTree(d.tree)
  const canon = defById.get(t.id)!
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

function generateLean(): string {
  const lines: string[] = [
    "/-",
    "  AUTO-GENERATED BY `core/export.ts` — DO NOT EDIT BY HAND.",
    `  Sources: core/{primitives,eff,sym_machine,kernel}.disp (root: ${targetRoot})`,
    `  Root SHA-256: ${rootHash}`,
    `  Reachable unique DAG nodes: ${uniqueNodeCount} (${dagNodes.length} shared internal bindings, ${exportedDefs.length} exported defs)`,
    "-/",
    "import Tree",
    "",
    "namespace DispCore",
    "namespace KernelTree",
    "",
    `def kernelHash : String := "${rootHash}"`,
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
  lines.push("", `def t_B : Tree := t_${targetRoot}`, "", "end KernelTree", "end DispCore", "")
  return lines.join("\n")
}

function generateRocq(): string {
  const lines: string[] = [
    "(*",
    "  AUTO-GENERATED BY `core/export.ts` — DO NOT EDIT BY HAND.",
    `  Sources: core/{primitives,eff,sym_machine,kernel}.disp (root: ${targetRoot})`,
    `  Root SHA-256: ${rootHash}`,
    `  Reachable unique DAG nodes: ${uniqueNodeCount} (${dagNodes.length} shared internal bindings, ${exportedDefs.length} exported defs)`,
    "*)",
    "From DispCore Require Import Tree.",
    "",
    "Module KernelTree.",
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
  lines.push("", `Definition t_B : Tree := t_${targetRoot}.`, "", "End KernelTree.", "")
  return lines.join("\n")
}

const HANDLER_NAMES = ["h_fail", "h_pure", "h_pi", "h_univ", "h_ind", "h_w"] as const
const STACK_SPECS: Record<string, string[]> = {
  H_PURE: ["h_pure", "h_fail"],
  H_BASE: ["h_pure", "h_pi", "h_univ", "h_fail"],
  H_IND:  ["h_pure", "h_pi", "h_univ", "h_ind", "h_fail"],
  H_FULL: ["h_pure", "h_pi", "h_univ", "h_ind", "h_w", "h_fail"],
}

function generateLock(): string {
  const defHashes: Record<string, string> = {}
  for (const d of exportedDefs) defHashes[d.lockName] = canonicalHash(d.tree)
  const handlers: Record<string, string> = {}
  for (const h of HANDLER_NAMES) {
    if (defHashes[h]) handlers[h] = defHashes[h]
  }
  const stacks: Record<string, { sha256: string; handlers: string[] }> = {}
  for (const [stackName, list] of Object.entries(STACK_SPECS)) {
    if (defHashes[stackName]) {
      stacks[stackName] = { sha256: defHashes[stackName], handlers: list }
    }
  }
  return JSON.stringify(
    {
      schemaVersion: 2,
      source: "core/kernel.disp",
      sources: [
        "core/primitives.disp",
        "core/eff.disp",
        "core/sym_machine.disp",
        "core/kernel.disp",
      ],
      primitives: "core/primitives.disp",
      root: targetRoot,
      rootSha256: rootHash,
      handlers,
      stacks,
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

const KERNEL_ALWAYS = new Set([
  "test", "triage", "select", "cond_t", "cond_f", "cond", "pair", "and", "or", "not", "wait", "omega", "fix", "succ", "cons",
  "v_conc", "v_sym", "v_call", "Ops_mk_req",
  "eff_pure", "eff_op", "eff_val", "eff_op_val", "eff_op_k", "perform",
  "Eq", "Sigma", "Pi", "Universe", "W", "Pair", "Fn", "Any", "Empty", "sup",
])
const KERNEL_CTOR = new Set(["is_leaf", "is_stem", "is_fork", "pair_fst", "pair_snd"])
const KERNEL_SKIP = new Set([
  "seal", "is_ns_op", "b_as_apply", "Sigma_h", "Bool", "row_has", "Ty.v_fn", "Ty.is_pred",
  "eff_bind", "peel", "eff_map_op", "or_rule", "rule_none", "rule_id", "rule_rw", "rule_cut_elim",
  "rule_pause_fix", "rule_teq", "rule_env", "base_rules", "m_step", "m_steps",
  "handle_prism",
])
const KERNEL_REC_ARG: Record<string, number> = {
  stack_caps: 0,
  eff_engine: 1,
  check_module_eff: 2,
}
const KERNEL_EXPLICIT: Record<string, { params: string[]; rec: number | null }> = {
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
}
for (const [fullName, info] of implMethods) {
  const idName = leanId(fullName)
  if (!KERNEL_EXPLICIT[idName]) {
    KERNEL_EXPLICIT[idName] = { params: info.params, rec: info.rec ? (KERNEL_REC_ARG[idName] ?? 0) : null }
  }
}

const lift = skipLift
  ? null
  : generateLift({
      defs: exportedDefs,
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
        skip: KERNEL_SKIP,
        explicit: KERNEL_EXPLICIT,
        recArg: KERNEL_REC_ARG,
        treeModule: "KernelTree",
        liftModule: "KernelLift",
        namespace: "DispCore",
        rocqLibPkg: "DispCore",
        rocqTreePkg: "DispCore",
        sourceLabel: "core/{primitives,eff,sym_machine,kernel}.disp",
      },
    })

if (checkOnly) {
  let ok = true
  const pairs: [string, string][] = [
    [LEAN_OUT, leanContent],
    [ROCQ_OUT, rocqContent],
    [LOCK_OUT, lockContent],
  ]
  if (lift) {
    pairs.push([LEAN_LIFT_OUT, lift.lean], [ROCQ_LIFT_OUT, lift.rocq])
  }
  for (const [path, expected] of pairs) {
    if (!existsSync(path) || readFileSync(path, "utf8") !== expected) {
      console.error(`core/export.ts --check: stale or missing ${path}`)
      ok = false
    }
  }
  if (!ok) process.exit(1)
  console.log(`core/export.ts --check: OK (${targetRoot} sha256=${rootHash.slice(0, 16)}…, ${uniqueNodeCount} unique DAG nodes)`)
} else {
  mkdirSync(dirname(LEAN_OUT), { recursive: true })
  mkdirSync(dirname(ROCQ_OUT), { recursive: true })
  writeFileSync(LEAN_OUT, leanContent)
  writeFileSync(ROCQ_OUT, rocqContent)
  writeFileSync(LOCK_OUT, lockContent)
  if (lift) {
    writeFileSync(LEAN_LIFT_OUT, lift.lean)
    writeFileSync(ROCQ_LIFT_OUT, lift.rocq)
  }
  console.log(
    `core/export.ts: exported ${exportedDefs.length} defs + ${dagNodes.length} shared DAG nodes ` +
    `(${uniqueNodeCount} unique nodes, ${targetRoot} sha256=${rootHash.slice(0, 16)}…)`,
  )
}
