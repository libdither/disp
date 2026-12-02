// Library compression: verified winners → a few parameterized templates.
//
// Each winner splits into a SKELETON (its control structure, with every maximal pure expression
// cut out as a slot `$`) and the expression FRAGMENTS that filled the slots.
//
// Word programs (WFunc): fragments and all their subexpressions are grouped by shape and
// anti-unified (Plotkin's least general generalization): a position where the group disagrees
// becomes a typed hole — `?OP` (any binary op), `?CMP` (when every disagreeing op is a
// comparison), `?CONST`, `?LOCAL`. Skeletons are deduplicated as they are.
//
// Tree programs (WTFunc): every slot is typed by its role (a loop condition, a value, the answer),
// and a run of `$, lset i` pairs (an ACTION: compute, store in a local) becomes an `actions{m..n}`
// node. Fragments are stored with their locals abstracted in order of first use (`?L0`, `?L1`:
// `[lget 0, tchild1, lset 0]` and `[lget 1, tchild1, lset 1]` are one fragment), so two winners
// that do the same thing to different locals share it. An actions node learned from runs of k
// actions stands for 1..k+1 of them.
//
// Round 1 proposes skeletons filled with fragment instances (proposer.ts).

import { BIN_OPS, CMP_OPS, isCmp, isTreeOp, nodeCount, formatBody, type BinOp, type TreeOp, type WFunc, type WInstr } from "./ast.js"
import { readFileSync, writeFileSync, existsSync } from "node:fs"

export type TreeUnOp = "TTag" | "TChild0" | "TChild1" | "TMkStem"
export type TreeBinOp = "TMkFork" | "TEq" | "TApply"
const TREE_UN: readonly string[] = ["TTag", "TChild0", "TChild1", "TMkStem"]
const TREE_BIN: readonly string[] = ["TMkFork", "TEq", "TApply"]

/// A local: an index, a free hole, or a variable `?Lk` (the k-th distinct local the fragment uses).
export type LocalRef = number | "?LOCAL" | `?L${number}`
export type TExpr =
  | { t: "lget"; i: LocalRef }
  | { t: "const"; v: bigint | "?CONST" }
  | { t: "leaf" }
  | { t: "un"; op: TreeUnOp; a: TExpr }
  | { t: "bin"; op: BinOp | TreeBinOp | "?OP" | "?CMP"; a: TExpr; b: TExpr }

export type SlotRole = "cond" | "value" | "ret"
/// A skeleton instruction: a slot, a run of actions (tree skeletons), or an instruction whose
/// nested bodies are skeletons.
export type SNode =
  | { op: "Slot"; role?: SlotRole }
  | { op: "Actions"; min: number; max: number }
  | { op: "If"; then: SNode[]; else: SNode[] }
  | { op: "Block" | "Loop"; body: SNode[] }
  | Exclude<WInstr, { op: "If" | "Block" | "Loop" }>

export interface Fragment {
  id: string
  expr: TExpr
  uses: number
  /// tree fragments: the slot role it filled, or "action" (then `set` is the local it stores to)
  role?: SlotRole | "action"
  set?: LocalRef
}
export interface Skeleton {
  id: string
  numLocals: number
  memWords: number
  body: SNode[]
  slots: number
  uses: number
  /// a WTFunc skeleton: slots are typed, `locals` is arity + numLocals (the arity is the target's)
  isTree?: boolean
  locals?: number
}

export interface CompressionReport {
  winners: number
  rawNodes: number
  templateNodes: number
  encodingNodes: number
  compressedNodes: number
  ratio: number
}

export interface Library {
  skeletons: Skeleton[]
  fragments: Fragment[]
  report: CompressionReport
}

// ---- Expressions ⇄ postfix code

const isBin = (i: WInstr): i is { op: BinOp } => (BIN_OPS as readonly string[]).includes(i.op)
const asIndex = (i: LocalRef): number => {
  if (typeof i !== "number") throw new Error(`exprCode: unfilled local ${i}`)
  return i
}

export function exprCode(e: TExpr): WInstr[] {
  if (e.t === "lget") return [{ op: "LGet", i: asIndex(e.i) }]
  if (e.t === "const") return [{ op: "Const", v: e.v as bigint }]
  if (e.t === "leaf") return [{ op: "TLeaf" }]
  if (e.t === "un") return [...exprCode(e.a), { op: e.op }]
  return [...exprCode(e.a), ...exprCode(e.b), { op: e.op as BinOp | TreeOp }]
}
export const exprSize = (e: TExpr): number => (e.t === "bin" ? 1 + exprSize(e.a) + exprSize(e.b) : e.t === "un" ? 1 + exprSize(e.a) : 1)
/// Template nodes: an instruction and its payload count one each; a hole counts one.
const exprNodes = (e: TExpr): number =>
  e.t === "bin" ? 1 + exprNodes(e.a) + exprNodes(e.b) : e.t === "un" ? 1 + exprNodes(e.a) : e.t === "leaf" ? 1 : 2
const isHole = (x: unknown) => typeof x === "string" && x.startsWith("?")
const exprHoles = (e: TExpr): number =>
  e.t === "bin" ? (isHole(e.op) ? 1 : 0) + exprHoles(e.a) + exprHoles(e.b)
    : e.t === "un" ? exprHoles(e.a)
      : e.t === "lget" ? (e.i === "?LOCAL" ? 1 : 0) : e.t === "const" ? (e.v === "?CONST" ? 1 : 0) : 0
const shape = (e: TExpr): string =>
  e.t === "bin" ? (TREE_BIN.includes(e.op) ? `(${shape(e.a)} ${shape(e.b)} ${e.op})` : `(${shape(e.a)} ${shape(e.b)})`)
    : e.t === "un" ? `(${shape(e.a)} ${e.op})` : e.t === "lget" ? "L" : e.t === "leaf" ? "T" : "C"
const lower = (op: string) => (isTreeOp(op) ? op.toLowerCase() : op.replace(/([a-z])([A-Z])/g, "$1_$2").toLowerCase())

export function formatExpr(e: TExpr): string {
  const go = (x: TExpr): string[] =>
    x.t === "bin" ? [...go(x.a), ...go(x.b), isHole(x.op) ? x.op : lower(x.op)]
      : x.t === "un" ? [...go(x.a), lower(x.op)]
        : x.t === "lget" ? [`lget ${x.i}`] : x.t === "leaf" ? ["tleaf"] : [`const ${x.v}`]
  return `[${go(e).join(", ")}]`
}

/// Split a body into a skeleton and its fragments (left to right, nested bodies included).
export function decompose(body: WInstr[]): { skel: SNode[]; frags: TExpr[] } {
  const frags: TExpr[] = []
  const go = (code: WInstr[]): SNode[] => {
    const out: SNode[] = []
    let pending: TExpr[] = []
    const flush = () => {
      for (const e of pending) {
        frags.push(e)
        out.push({ op: "Slot" })
      }
      pending = []
    }
    for (const i of code) {
      if (i.op === "LGet") pending.push({ t: "lget", i: i.i })
      else if (i.op === "Const") pending.push({ t: "const", v: i.v })
      else if (i.op === "TLeaf") pending.push({ t: "leaf" })
      else if (TREE_UN.includes(i.op) && pending.length >= 1) pending.push({ t: "un", op: i.op as TreeUnOp, a: pending.pop()! })
      else if ((isBin(i) || TREE_BIN.includes(i.op)) && pending.length >= 2) {
        const b = pending.pop()!, a = pending.pop()!
        pending.push({ t: "bin", op: i.op as BinOp | TreeBinOp, a, b })
      } else {
        flush()
        if (i.op === "If") out.push({ op: "If", then: go(i.then), else: go(i.else) })
        else if (i.op === "Block" || i.op === "Loop") out.push({ op: i.op, body: go(i.body) })
        else out.push(i as SNode)
      }
    }
    flush()
    return out
  }
  return { skel: go(body), frags }
}

function skelNodes(body: SNode[]): number {
  let n = 0
  for (const i of body) {
    if (i.op === "Slot") n += 1
    else if (i.op === "Actions") n += 3
    else if (i.op === "If") n += 3 + skelNodes(i.then) + skelNodes(i.else)
    else if (i.op === "Block" || i.op === "Loop") n += 2 + skelNodes(i.body)
    else n += nodeCount([i as WInstr])
  }
  return n
}

export function formatSkeleton(body: SNode[]): string {
  const go = (b: SNode[]): string => `[${b.map(i =>
    i.op === "Slot" ? (i.role ? `$${i.role}` : "$") : i.op === "Actions" ? `actions{${i.min}..${i.max}}`
      : i.op === "If" ? `if ${go(i.then)} else ${go(i.else)}`
        : i.op === "Block" || i.op === "Loop" ? `${i.op.toLowerCase()} ${go(i.body)}` : formatBody([i as WInstr]).slice(1, -1)).join(", ")}]`
  return go(body)
}

// ---- Anti-unification (word fragments)

function lggOp(a: TExpr & { t: "bin" }, b: TExpr & { t: "bin" }): (TExpr & { t: "bin" })["op"] {
  if (a.op === b.op) return a.op
  const cmp = (o: string) => o === "?CMP" || (!o.startsWith("?") && isCmp(o as BinOp))
  return cmp(a.op) && cmp(b.op) ? "?CMP" : "?OP"
}
/// The least general generalization of two same-shape expressions.
export function lgg(x: TExpr, y: TExpr): TExpr {
  if (x.t === "lget" && y.t === "lget") return { t: "lget", i: x.i === y.i ? x.i : "?LOCAL" }
  if (x.t === "const" && y.t === "const") return { t: "const", v: x.v === y.v ? x.v : "?CONST" }
  if (x.t === "leaf" && y.t === "leaf") return x
  if (x.t === "un" && y.t === "un" && x.op === y.op) return { t: "un", op: x.op, a: lgg(x.a, y.a) }
  if (x.t === "bin" && y.t === "bin") return { t: "bin", op: lggOp(x, y), a: lgg(x.a, y.a), b: lgg(x.b, y.b) }
  throw new Error("lgg: shapes differ")
}

const subterms = (e: TExpr): TExpr[] => (e.t === "bin" ? [e, ...subterms(e.a), ...subterms(e.b)] : e.t === "un" ? [e, ...subterms(e.a)] : [e])
const json = (x: unknown) => JSON.stringify(x, (_k, v) => (typeof v === "bigint" ? v.toString() : v))

/// Compress verified winners (word and tree programs alike) into a library.
export function compress(winners: WFunc[]): Library {
  const words = winners.filter(w => !w.isTree), trees = winners.filter(w => w.isTree)
  const decomposed = words.map(w => ({ w, ...decompose(w.body) }))

  // fragments: every slot filler and its subexpressions, grouped by shape, anti-unified
  const groups = new Map<string, TExpr[]>()
  for (const d of decomposed) for (const f of d.frags) for (const e of subterms(f)) {
    const k = shape(e)
    groups.set(k, [...(groups.get(k) ?? []), e])
  }
  const wordFrags: Fragment[] = [...groups.entries()]
    .map(([_shape, es]) => ({ id: "", expr: es.reduce(lgg), uses: es.length }))
    .sort((a, b) => b.uses - a.uses || exprSize(a.expr) - exprSize(b.expr))
  const fragmentOf = (e: TExpr) => wordFrags.find(f => shape(f.expr) === shape(e))!

  // skeletons, deduplicated
  const skels = new Map<string, Skeleton>()
  for (const d of decomposed) {
    const key = json([d.w.numLocals, d.w.memWords, d.skel])
    const s = skels.get(key)
    if (s) s.uses++
    else skels.set(key, { id: "", numLocals: d.w.numLocals, memWords: d.w.memWords, body: d.skel, slots: d.frags.length, uses: 1 })
  }

  const tree = compressTrees(trees)
  const skeletons = [...skels.values(), ...tree.skeletons].sort((a, b) => b.uses - a.uses).map((s, i) => ({ ...s, id: `S${i}` }))
  const fragments = [...wordFrags, ...tree.fragments].map((f, i) => ({ ...f, id: `F${i}` }))

  const rawNodes = winners.reduce((n, w) => n + nodeCount(w.body), 0)
  const templateNodes = skeletons.reduce((n, s) => n + skelNodes(s.body), 0) + fragments.reduce((n, f) => n + exprNodes(f.expr) + (f.role === "action" ? 2 : 0), 0)
  // each winner: a skeleton reference, then per slot a fragment reference and its hole fillings
  const encodingNodes = decomposed.reduce((n, d) => n + 1 + d.frags.reduce((m, f) => m + 1 + exprHoles(fragmentOf(f).expr), 0), 0) + tree.encodingNodes
  const compressedNodes = templateNodes + encodingNodes
  return {
    skeletons, fragments,
    report: { winners: winners.length, rawNodes, templateNodes, encodingNodes, compressedNodes, ratio: rawNodes / compressedNodes },
  }
}

// ---- Tree winners: typed slots, actions, locals abstracted

/// `e`'s locals as variables `?L0`, `?L1`, … in order of first use (plus `set`, used last).
function abstractLocals(e: TExpr, set?: number): { expr: TExpr; set?: LocalRef; vars: number } {
  const seen: number[] = []
  const v = (i: number): LocalRef => {
    let k = seen.indexOf(i)
    if (k < 0) k = seen.push(i) - 1
    return `?L${k}`
  }
  const go = (x: TExpr): TExpr =>
    x.t === "lget" && typeof x.i === "number" ? { t: "lget", i: v(x.i) }
      : x.t === "un" ? { ...x, a: go(x.a) } : x.t === "bin" ? { ...x, a: go(x.a), b: go(x.b) } : x
  const expr = go(e)
  const s = set === undefined ? undefined : v(set)
  return { expr, set: s, vars: seen.length }
}

/// A tree skeleton: slots typed by role, `$, lset i` runs as actions nodes. Returns the
/// skeleton and what filled it, in order.
function treeSkeleton(body: WInstr[]): { skel: SNode[]; fills: { role: SlotRole | "action"; expr: TExpr; set?: number }[]; runs: number[] } {
  const { skel, frags } = decompose(body)
  let k = 0
  const fills: { role: SlotRole | "action"; expr: TExpr; set?: number }[] = []
  const runs: number[] = []
  const go = (b: SNode[], top: boolean): SNode[] => {
    const out: SNode[] = []
    for (let j = 0; j < b.length; j++) {
      const i = b[j]
      if (i.op === "Slot" && b[j + 1]?.op === "LSet") {
        let n = 0
        while (b[j]?.op === "Slot" && b[j + 1]?.op === "LSet") {
          fills.push({ role: "action", expr: frags[k++], set: (b[j + 1] as { i: number }).i })
          n++
          j += 2
        }
        j--
        runs.push(n)
        out.push({ op: "Actions", min: n, max: n })
      } else if (i.op === "Slot") {
        const nextIsCond = b[j + 1]?.op === "If" || b[j + 1]?.op === "BrIf"
        const role: SlotRole = nextIsCond ? "cond" : top && j === b.length - 1 ? "ret" : "value"
        fills.push({ role, expr: frags[k++] })
        out.push({ op: "Slot", role })
      } else if (i.op === "If") out.push({ op: "If", then: go(i.then, false), else: go(i.else, false) })
      else if (i.op === "Block" || i.op === "Loop") out.push({ op: i.op, body: go(i.body, false) })
      else out.push(i)
    }
    return out
  }
  return { skel: go(skel, true), fills, runs }
}

/// An actions node learned from runs of k actions stands for 1..k+1.
const widen = (b: SNode[]): SNode[] => b.map(i =>
  i.op === "Actions" ? { ...i, min: 1, max: i.max + 1 }
    : i.op === "If" ? { ...i, then: widen(i.then), else: widen(i.else) }
      : i.op === "Block" || i.op === "Loop" ? { ...i, body: widen(i.body) } : i)
const countSlots = (b: SNode[]): number => b.reduce((n, i) =>
  n + (i.op === "Slot" ? 1 : i.op === "If" ? countSlots(i.then) + countSlots(i.else) : i.op === "Block" || i.op === "Loop" ? countSlots(i.body) : 0), 0)

function compressTrees(winners: WFunc[]): { skeletons: Skeleton[]; fragments: Fragment[]; encodingNodes: number } {
  const skels = new Map<string, Skeleton & { runMax: number }>()
  const frags = new Map<string, Fragment>()
  let encodingNodes = 0
  for (const w of winners) {
    const { skel, fills } = treeSkeleton(w.body)
    const locals = w.arity + w.numLocals
    // actions nodes compare by shape alone; their counts are merged below
    const key = json([locals, w.memWords, skel.map(function strip(i: SNode): SNode {
      return i.op === "Actions" ? { op: "Actions", min: 0, max: 0 } : i.op === "If" ? { ...i, then: i.then.map(strip), else: i.else.map(strip) } : i.op === "Block" || i.op === "Loop" ? { ...i, body: i.body.map(strip) } : i
    })])
    const s = skels.get(key)
    if (s) {
      s.uses++
      const merge = (a: SNode[], b: SNode[]) => a.forEach((x, j) => {
        const y = b[j]
        if (x.op === "Actions" && y.op === "Actions") x.max = Math.max(x.max, y.max)
        else if (x.op === "If" && y.op === "If") { merge(x.then, y.then); merge(x.else, y.else) }
        else if ((x.op === "Block" || x.op === "Loop") && (y.op === "Block" || y.op === "Loop")) merge(x.body, y.body)
      })
      merge(s.body, skel)
    } else skels.set(key, { id: "", numLocals: w.numLocals, memWords: w.memWords, body: skel, slots: countSlots(skel), uses: 1, isTree: true, locals, runMax: 0 })
    encodingNodes += 1
    for (const f of fills) {
      const a = abstractLocals(f.expr, f.set)
      const k = json([f.role, a.expr, a.set])
      const g = frags.get(k)
      if (g) g.uses++
      else frags.set(k, { id: "", expr: a.expr, uses: 1, role: f.role, ...(a.set === undefined ? {} : { set: a.set }) })
      encodingNodes += 1 + a.vars
    }
  }
  const skeletons = [...skels.values()].map(({ runMax: _r, ...s }) => ({ ...s, body: widen(s.body) }))
  const fragments = [...frags.values()].sort((a, b) => b.uses - a.uses || exprSize(a.expr) - exprSize(b.expr))
  return { skeletons, fragments, encodingNodes }
}

// ---- Instantiation

/// Every concrete expression a word fragment template stands for.
export function instances(e: TExpr, arity: number, consts: readonly bigint[]): TExpr[] {
  if (e.t === "lget") return e.i === "?LOCAL" ? Array.from({ length: arity }, (_, i) => ({ t: "lget" as const, i })) : typeof e.i === "number" && e.i < arity ? [e] : []
  if (e.t === "const") return e.v === "?CONST" ? consts.map(v => ({ t: "const" as const, v })) : [e]
  if (e.t === "leaf") return [e]
  if (e.t === "un") return instances(e.a, arity, consts).map(a => ({ ...e, a }))
  const ops: readonly (BinOp | TreeBinOp)[] = e.op === "?OP" ? BIN_OPS : e.op === "?CMP" ? CMP_OPS : [e.op]
  const out: TExpr[] = []
  for (const a of instances(e.a, arity, consts)) for (const b of instances(e.b, arity, consts)) for (const op of ops) out.push({ t: "bin", op, a, b })
  return out
}

/// A tree fragment with its variables `?Lk` given locals (every assignment over `locals`
/// locals), as postfix code; an action ends with its `lset`.
export function treeInstances(f: Fragment, locals: number): WInstr[][] {
  const vars = new Set<number>()
  const collect = (x: TExpr) => {
    if (x.t === "lget" && typeof x.i === "string" && x.i.startsWith("?L") && x.i !== "?LOCAL") vars.add(Number(x.i.slice(2)))
    if (x.t === "un") collect(x.a)
    if (x.t === "bin") { collect(x.a); collect(x.b) }
  }
  collect(f.expr)
  if (typeof f.set === "string") vars.add(Number(f.set.slice(2)))
  const n = vars.size
  const out: WInstr[][] = []
  const env: number[] = []
  const subst = (x: TExpr): TExpr =>
    x.t === "lget" && typeof x.i === "string" ? { t: "lget", i: env[Number(x.i.slice(2))] }
      : x.t === "un" ? { ...x, a: subst(x.a) } : x.t === "bin" ? { ...x, a: subst(x.a), b: subst(x.b) } : x
  const go = (k: number) => {
    if (k === n) {
      const code = exprCode(subst(f.expr))
      out.push(f.role === "action" ? [...code, { op: "LSet", i: typeof f.set === "string" ? env[Number(f.set.slice(2))] : (f.set as number) }] : code)
      return
    }
    for (let i = 0; i < locals; i++) {
      env[k] = i
      go(k + 1)
    }
  }
  go(0)
  return out
}

/// The function a skeleton stands for once its slots hold `fills` (postfix code, in slot order;
/// an actions node takes one fill, its whole run).
export function fill(skel: Skeleton, arity: number, fills: WInstr[][]): WFunc {
  let k = 0
  const go = (b: SNode[]): WInstr[] => b.flatMap((i): WInstr[] =>
    i.op === "Slot" || i.op === "Actions" ? fills[k++] ?? []
      : i.op === "If" ? [{ op: "If", then: go(i.then), else: go(i.else) }]
        : i.op === "Block" || i.op === "Loop" ? [{ op: i.op, body: go(i.body) }] : [i as WInstr])
  const numLocals = skel.isTree ? Math.max(0, (skel.locals ?? arity) - arity) : skel.numLocals
  return { arity, numLocals, memWords: skel.memWords, body: go(skel.body), ...(skel.isTree ? { isTree: true } : {}) }
}

export function formatLibrary(lib: Library): string[] {
  return [
    ...lib.skeletons.map(s => `${s.id} ${s.isTree ? "tree " : ""}${formatSkeleton(s.body)}  (${s.uses} winner${s.uses === 1 ? "" : "s"})`),
    ...lib.fragments.map(f => `${f.id} ${f.role ? `${f.role} ` : ""}${formatExpr(f.expr)}${f.set !== undefined ? ` → lset ${f.set}` : ""}  (${f.uses} occurrence${f.uses === 1 ? "" : "s"})`),
  ]
}

// ---- Persistence (JSON, bigints tagged)

export const LIBRARY_VERSION = 1
export function serializeLibrary(lib: Library): string {
  return JSON.stringify({ version: LIBRARY_VERSION, library: lib }, (_k, v) => (typeof v === "bigint" ? { $bigint: v.toString() } : v), 2)
}
export function deserializeLibrary(text: string): Library {
  const doc = JSON.parse(text, (_k, v) => (v && typeof v === "object" && typeof v.$bigint === "string" ? BigInt(v.$bigint) : v))
  if (doc?.version !== LIBRARY_VERSION) throw new Error(`library version ${doc?.version}, expected ${LIBRARY_VERSION}`)
  return doc.library as Library
}
export function saveLibrary(path: string, lib: Library): void { writeFileSync(path, serializeLibrary(lib) + "\n") }
export function loadLibrary(path: string): Library | null {
  if (!existsSync(path)) return null
  return deserializeLibrary(readFileSync(path, "utf8"))
}
