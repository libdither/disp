// Layer 0 (Binary Tree), Layer 1 (Nameless Content-Addressed Core IR),
// Layer 2 (Presentation Overlays), Layer 3 (Naming Schemes), and Versioned Store.

export type Hash = string
export type DefId = string

/// Layer 1: Nameless, syntax-agnostic, content-addressed Core IR.
export type CoreNode =
  | { tag: "bvar"; index: number }
  | { tag: "ref"; hash: Hash }
  | { tag: "lit"; kind: "nat"; value: number }
  | { tag: "lit"; kind: "str"; value: string }
  | { tag: "app"; fn: CoreNode; arg: CoreNode }
  | { tag: "lam"; body: CoreNode }
  | { tag: "let"; value: CoreNode; body: CoreNode }
  | { tag: "pi"; domain: CoreNode; codomain: CoreNode }
  | { tag: "rec"; fields: [string, CoreNode][] }

/// Canonical primitive hashes (language- and name-independent).
export const PRIM = {
  if: "#p.if00000001",
  fix: "#p.fix0000002",
  add: "#p.add0000003",
  sub: "#p.sub0000004",
  mul: "#p.mul0000005",
  eq: "#p.eq00000006",
  lt: "#p.lt00000007",
  succ: "#p.suc0000008",
  pred: "#p.prd0000009",
  is_zero: "#p.isz000000a",
  true: "#p.tru000000b",
  false: "#p.fls000000c",
  not: "#p.not000000d",
  and: "#p.and000000e",
  or: "#p.or0000000f",
  nil: "#p.nil0000010",
  cons: "#p.cns0000011",
  is_nil: "#p.inl0000012",
  head: "#p.hd00000013",
  tail: "#p.tl00000014",
  pair: "#p.par0000015",
  fst: "#p.fst0000016",
  snd: "#p.snd0000017",
  Nat: "#t.Nat0000018",
  Bool: "#t.Bol0000019",
  Str: "#t.Str000001a",
  Type: "#t.Typ000001b",
  List: "#t.Lst000001c",
} as const

export const PRIM_DEFAULT_NAMES: Record<Hash, string> = {
  [PRIM.if]: "cond",
  [PRIM.fix]: "fix",
  [PRIM.add]: "nat_add",
  [PRIM.sub]: "nat_sub",
  [PRIM.mul]: "nat_mul",
  [PRIM.eq]: "nat_eq",
  [PRIM.lt]: "nat_lt",
  [PRIM.succ]: "succ",
  [PRIM.pred]: "nat_pred",
  [PRIM.is_zero]: "is_zero",
  [PRIM.true]: "true",
  [PRIM.false]: "false",
  [PRIM.not]: "not",
  [PRIM.and]: "and",
  [PRIM.or]: "or",
  [PRIM.nil]: "nil",
  [PRIM.cons]: "cons",
  [PRIM.is_nil]: "is_nil",
  [PRIM.head]: "head",
  [PRIM.tail]: "tail",
  [PRIM.pair]: "pair",
  [PRIM.fst]: "fst",
  [PRIM.snd]: "snd",
  [PRIM.Nat]: "Nat",
  [PRIM.Bool]: "Bool",
  [PRIM.Str]: "Str",
  [PRIM.Type]: "Type",
  [PRIM.List]: "List",
}

// ── Constructors ──────────────────────────────────────────────────────────────

export const bvar = (index: number): CoreNode => ({ tag: "bvar", index })
export const ref = (hash: Hash): CoreNode => ({ tag: "ref", hash })
export const natLit = (value: number): CoreNode => ({ tag: "lit", kind: "nat", value })
export const strLit = (value: string): CoreNode => ({ tag: "lit", kind: "str", value })
export const app = (fn: CoreNode, arg: CoreNode): CoreNode => ({ tag: "app", fn, arg })
export const apps = (fn: CoreNode, ...args: CoreNode[]): CoreNode =>
  args.reduce((acc, a) => app(acc, a), fn)
export const lam = (body: CoreNode): CoreNode => ({ tag: "lam", body })
export const letBind = (value: CoreNode, body: CoreNode): CoreNode => ({ tag: "let", value, body })
export const pi = (domain: CoreNode, codomain: CoreNode): CoreNode => ({ tag: "pi", domain, codomain })
export const rec = (fields: [string, CoreNode][]): CoreNode => ({ tag: "rec", fields })

/// Structural helpers for recognizing canonical patterns in Core IR.
export function asIf(node: CoreNode): { cond: CoreNode; thenBr: CoreNode; elseBr: CoreNode } | null {
  if (
    node.tag === "app" &&
    node.fn.tag === "app" &&
    node.fn.fn.tag === "app" &&
    node.fn.fn.fn.tag === "ref" &&
    node.fn.fn.fn.hash === PRIM.if
  ) {
    return { cond: node.fn.fn.arg, thenBr: node.fn.arg, elseBr: node.arg }
  }
  return null
}

export function mkIf(cond: CoreNode, thenBr: CoreNode, elseBr: CoreNode): CoreNode {
  return apps(ref(PRIM.if), cond, thenBr, elseBr)
}

export function asListLit(node: CoreNode): CoreNode[] | null {
  const elems: CoreNode[] = []
  let cur = node
  while (
    cur.tag === "app" &&
    cur.fn.tag === "app" &&
    cur.fn.fn.tag === "ref" &&
    cur.fn.fn.hash === PRIM.cons
  ) {
    elems.push(cur.fn.arg)
    cur = cur.arg
  }
  if (cur.tag === "ref" && cur.hash === PRIM.nil) return elems
  return null
}

export function mkListLit(elems: CoreNode[]): CoreNode {
  let acc: CoreNode = ref(PRIM.nil)
  for (let i = elems.length - 1; i >= 0; i--) {
    acc = apps(ref(PRIM.cons), elems[i], acc)
  }
  return acc
}

export function asBinaryRef(node: CoreNode): { hash: Hash; left: CoreNode; right: CoreNode } | null {
  if (
    node.tag === "app" &&
    node.fn.tag === "app" &&
    node.fn.fn.tag === "ref"
  ) {
    return { hash: node.fn.fn.hash, left: node.fn.arg, right: node.arg }
  }
  return null
}

/// Check if a CoreNode mentions bvar(target) at the given binder depth.
export function mentionsBvar(node: CoreNode, target: number): boolean {
  switch (node.tag) {
    case "bvar": return node.index === target
    case "ref":
    case "lit": return false
    case "app": return mentionsBvar(node.fn, target) || mentionsBvar(node.arg, target)
    case "lam": return mentionsBvar(node.body, target + 1)
    case "let": return mentionsBvar(node.value, target) || mentionsBvar(node.body, target + 1)
    case "pi": return mentionsBvar(node.domain, target) || mentionsBvar(node.codomain, target + 1)
    case "rec": return node.fields.some(([, v]) => mentionsBvar(v, target))
  }
}

/// Shift de Bruijn indices >= cutoff by delta.
export function shiftBvars(node: CoreNode, delta: number, cutoff = 0): CoreNode {
  switch (node.tag) {
    case "bvar": return node.index >= cutoff ? bvar(node.index + delta) : node
    case "ref":
    case "lit": return node
    case "app": return app(shiftBvars(node.fn, delta, cutoff), shiftBvars(node.arg, delta, cutoff))
    case "lam": return lam(shiftBvars(node.body, delta, cutoff + 1))
    case "let": return letBind(shiftBvars(node.value, delta, cutoff), shiftBvars(node.body, delta, cutoff + 1))
    case "pi": return pi(shiftBvars(node.domain, delta, cutoff), shiftBvars(node.codomain, delta, cutoff + 1))
    case "rec": return rec(node.fields.map(([k, v]) => [k, shiftBvars(v, delta, cutoff)]))
  }
}

/// Canonical deterministic text serialization of a nameless CoreNode (bijective with the AST).
export function serializeCore(node: CoreNode): string {
  switch (node.tag) {
    case "bvar": return `^${node.index}`
    case "ref": return node.hash
    case "lit": return node.kind === "nat" ? `${node.value}` : JSON.stringify(node.value)
    case "app": return `(@ ${serializeCore(node.fn)} ${serializeCore(node.arg)})`
    case "lam": return `(\\ ${serializeCore(node.body)})`
    case "let": return `(let ${serializeCore(node.value)} ${serializeCore(node.body)})`
    case "pi": return `(pi ${serializeCore(node.domain)} ${serializeCore(node.codomain)})`
    case "rec": return `(rec ${node.fields.map(([k, v]) => `(${JSON.stringify(k)} ${serializeCore(v)})`).join(" ")})`
  }
}

/// Fast, deterministic 48-bit dual-FNV content hash (zero-dependency, sync in Node & browser).
export function shortHash(input: string, prefix = "#c."): Hash {
  let h1 = 0x811c9dc5 >>> 0
  let h2 = 0x01000193 >>> 0
  for (let i = 0; i < input.length; i++) {
    const ch = input.charCodeAt(i)
    h1 ^= ch
    h1 = Math.imul(h1, 0x01000193) >>> 0
    h2 ^= ch + (i & 0xff)
    h2 = Math.imul(h2, 0x85ebca6b) >>> 0
  }
  h1 ^= h1 >>> 16
  h2 ^= h2 >>> 13
  const hex1 = (h1 >>> 0).toString(16).padStart(8, "0")
  const hex2 = (h2 >>> 0).toString(16).padStart(8, "0").slice(0, 4)
  return `${prefix}${hex1}${hex2}`
}

export function hashCore(node: CoreNode): Hash {
  return shortHash(serializeCore(node), "#c.")
}

export function hashDef(body: CoreNode, type?: CoreNode | null): Hash {
  const s = `def:${serializeCore(body)}:${type ? serializeCore(type) : "_"}`
  return shortHash(s, "#d.")
}

// ── Layer 0: Disp Binary Tree Calculus Compilation (Bracket Abstraction) ─────

export type DispTree =
  | { t: "L"; h: Hash }
  | { t: "S"; c: DispTree; h: Hash }
  | { t: "F"; l: DispTree; r: DispTree; h: Hash }

const T_LEAF: DispTree = { t: "L", h: "#t.000000000000" }
const tStem = (c: DispTree): DispTree => ({ t: "S", c, h: shortHash(`S(${c.h})`, "#t.") })
const tFork = (l: DispTree, r: DispTree): DispTree => ({ t: "F", l, r, h: shortHash(`F(${l.h},${r.h})`, "#t.") })

// Standard tree-calculus combinators: K = t(t), S = t(t, t), I = t(t(t), t(t))
const T_K = tStem(T_LEAF)
const T_I = tFork(tStem(T_LEAF), tStem(T_LEAF))

type BA = { tag: "tree"; tree: DispTree } | { tag: "var"; idx: number } | { tag: "app"; f: BA; x: BA }

function coreToBA(node: CoreNode, resolveRef: (h: Hash) => DispTree, depth = 0): BA {
  switch (node.tag) {
    case "bvar": return { tag: "var", idx: depth - 1 - node.index }
    case "ref": return { tag: "tree", tree: resolveRef(node.hash) }
    case "lit": {
      if (node.kind === "nat") {
        let t = T_LEAF
        for (let i = 0; i < Math.min(node.value, 64); i++) t = tFork(T_LEAF, t)
        if (node.value > 64) t = tFork(T_LEAF, { t: "L", h: shortHash(`nat:${node.value}`, "#t.") })
        return { tag: "tree", tree: t }
      }
      return { tag: "tree", tree: { t: "L", h: shortHash(`str:${node.value}`, "#t.") } }
    }
    case "app": return { tag: "app", f: coreToBA(node.fn, resolveRef, depth), x: coreToBA(node.arg, resolveRef, depth) }
    case "lam": {
      const inner = coreToBA(node.body, resolveRef, depth + 1)
      return { tag: "tree", tree: abstractLevel(inner, depth) }
    }
    case "let": {
      const bodyLam = abstractLevel(coreToBA(node.body, resolveRef, depth + 1), depth)
      return { tag: "app", f: { tag: "tree", tree: bodyLam }, x: coreToBA(node.value, resolveRef, depth) }
    }
    case "pi": {
      const dom = coreToBA(node.domain, resolveRef, depth)
      const cod = abstractLevel(coreToBA(node.codomain, resolveRef, depth + 1), depth)
      const piTag: BA = { tag: "tree", tree: { t: "L", h: shortHash("Pi", "#t.") } }
      return { tag: "app", f: { tag: "app", f: piTag, x: dom }, x: { tag: "tree", tree: cod } }
    }
    case "rec": {
      let acc: BA = { tag: "tree", tree: T_LEAF }
      for (let i = node.fields.length - 1; i >= 0; i--) {
        const [k, v] = node.fields[i]
        const kNode: BA = { tag: "tree", tree: { t: "L", h: shortHash(`k:${k}`, "#t.") } }
        acc = { tag: "app", f: { tag: "app", f: kNode, x: coreToBA(v, resolveRef, depth) }, x: acc }
      }
      return acc
    }
  }
}

function baMentions(e: BA, lvl: number): boolean {
  if (e.tag === "tree") return false
  if (e.tag === "var") return e.idx === lvl
  return baMentions(e.f, lvl) || baMentions(e.x, lvl)
}

function baToTree(e: BA): DispTree {
  if (e.tag === "tree") return e.tree
  if (e.tag === "var") return { t: "L", h: shortHash(`free:${e.idx}`, "#t.") }
  return tFork(baToTree(e.f), baToTree(e.x))
}

function abstractLevel(e: BA, lvl: number): DispTree {
  if (!baMentions(e, lvl)) return tFork(T_K, baToTree(e))
  if (e.tag === "var" && e.idx === lvl) return T_I
  if (e.tag === "app") {
    if (e.x.tag === "var" && e.x.idx === lvl && !baMentions(e.f, lvl)) return baToTree(e.f)
    const af = abstractLevel(e.f, lvl)
    const ax = abstractLevel(e.x, lvl)
    return tFork(tFork(T_LEAF, af), ax)
  }
  return baToTree(e)
}

export function compileToDispTree(node: CoreNode, store: SemanticStore): DispTree {
  const resolveRef = (h: Hash): DispTree => {
    const def = store.defs.get(h)
    if (def) return { t: "L", h: def.treeHash }
    return { t: "L", h: shortHash(`prim:${h}`, "#t.") }
  }
  return baToTree(coreToBA(node, resolveRef, 0))
}

export function countTreeNodes(t: DispTree, seen = new Set<Hash>()): number {
  if (seen.has(t.h)) return 0
  seen.add(t.h)
  if (t.t === "L") return 1
  if (t.t === "S") return 1 + countTreeNodes(t.c, seen)
  return 1 + countTreeNodes(t.l, seen) + countTreeNodes(t.r, seen)
}

// ── Layer 2: Presentation Overlay ─────────────────────────────────────────────

export interface PresentationOverlay {
  doc?: string
  /// Human binder names keyed by path: e.g. "val", "val.0", "ty.0".
  binderNames: Record<string, string>
  /// Comments attached to Core IR node paths (rendered in every syntax's comment style!).
  comments: Record<string, string>
  /// Optional author hint to prefer pipe style at specific application paths.
  pipeHints: Record<string, boolean>
}

export function emptyOverlay(): PresentationOverlay {
  return { binderNames: {}, comments: {}, pipeHints: {} }
}

export function cloneOverlay(o: PresentationOverlay): PresentationOverlay {
  return {
    doc: o.doc,
    binderNames: { ...o.binderNames },
    comments: { ...o.comments },
    pipeHints: { ...o.pipeHints },
  }
}

export function overlaysEqual(a: PresentationOverlay, b: PresentationOverlay): boolean {
  return (
    (a.doc ?? "") === (b.doc ?? "") &&
    JSON.stringify(sortedRecord(a.binderNames)) === JSON.stringify(sortedRecord(b.binderNames)) &&
    JSON.stringify(sortedRecord(a.comments)) === JSON.stringify(sortedRecord(b.comments)) &&
    JSON.stringify(sortedRecord(a.pipeHints)) === JSON.stringify(sortedRecord(b.pipeHints))
  )
}

function sortedRecord<T>(r: Record<string, T>): Record<string, T> {
  const out: Record<string, T> = {}
  for (const k of Object.keys(r).sort()) out[k] = r[k]
  return out
}

// ── Layer 3: Naming Schemes ───────────────────────────────────────────────────

export type NameConvention = "snake" | "camel" | "kebab" | "short_math"

export interface NamingScheme {
  id: string
  label: string
  convention: NameConvention
  /// Explicit user overrides: hash -> preferred name (or defId -> preferred name).
  overrides: Record<string, string>
}

export function convertIdentifierCase(snake: string, conv: NameConvention): string {
  if (/^[A-Z]/.test(snake)) return snake // Type names stay Capitalized
  if (conv === "snake") return snake
  if (conv === "kebab") return snake.replace(/_/g, "-")
  if (conv === "camel") {
    return snake.replace(/_([a-z0-9])/g, (_, c: string) => c.toUpperCase())
  }
  // short_math: crisp mathematical aliases where natural
  const mathMap: Record<string, string> = {
    nat_add: "add",
    nat_sub: "sub",
    nat_mul: "mul",
    nat_eq: "eq",
    nat_lt: "lt",
    nat_pred: "pred",
    is_zero: "zeroQ",
    is_nil: "emptyQ",
    pipeline_demo: "pipeFlow",
    poly_id: "id",
    make_point: "pt",
    map_double: "map2x",
    list_map: "map",
    double: "dbl",
    inc: "inc",
  }
  return mathMap[snake] ?? snake.replace(/_([a-z0-9])/g, (_, c: string) => c.toUpperCase())
}

export function defaultNamingSchemes(): Record<string, NamingScheme> {
  return {
    snake: { id: "snake", label: "snake_case (Python / Rust / ML)", convention: "snake", overrides: {} },
    camel: { id: "camel", label: "camelCase (Haskell / JS)", convention: "camel", overrides: {} },
    kebab: { id: "kebab", label: "kebab-case (Lisp / Factor)", convention: "kebab", overrides: {} },
    short_math: { id: "short_math", label: "Concise / Math Aliases", convention: "short_math", overrides: {} },
  }
}

export interface ResolvedNameEnv {
  hashToName: Map<Hash, string>
  nameToHash: Map<string, Hash>
  defIdToHash: Map<DefId, Hash>
  hashToDefId: Map<Hash, DefId>
}

export function buildNameEnv(store: SemanticStore, scheme: NamingScheme, allowHyphen = false): ResolvedNameEnv {
  const hashToName = new Map<Hash, string>()
  const nameToHash = new Map<string, Hash>()
  const defIdToHash = new Map<DefId, Hash>()
  const hashToDefId = new Map<Hash, DefId>()

  const effConv: NameConvention =
    scheme.convention === "kebab" && !allowHyphen ? "snake" : scheme.convention

  const sanitize = (raw: string): string => (allowHyphen ? raw : raw.replace(/-/g, "_"))

  // 1. Primitives
  for (const [h, baseName] of Object.entries(PRIM_DEFAULT_NAMES)) {
    const chosen = sanitize(scheme.overrides[h] ?? convertIdentifierCase(baseName, effConv))
    hashToName.set(h, chosen)
    nameToHash.set(chosen, h)
  }

  // 2. Store definitions (current heads)
  for (const [defId, headHash] of store.heads.entries()) {
    defIdToHash.set(defId, headHash)
    hashToDefId.set(headHash, defId)
    const baseName = store.defaultNames.get(defId) ?? defId
    const chosen = sanitize(
      scheme.overrides[defId] ??
        scheme.overrides[headHash] ??
        convertIdentifierCase(baseName, effConv),
    )
    hashToName.set(headHash, chosen)
    nameToHash.set(chosen, headHash)
  }

  return { hashToName, nameToHash, defIdToHash, hashToDefId }
}

// ── Versioned Semantic Store ──────────────────────────────────────────────────

export interface StoredDef {
  hash: Hash
  treeHash: Hash
  treeSize: number
  body: CoreNode
  type?: CoreNode | null
  parentHash?: Hash | null
  createdAt: number
}

export interface CommitRecord {
  id: number
  defId: DefId
  layer: 1 | 2 | 3
  coreHash: Hash
  parentCoreHash?: Hash | null
  summary: string
  syntaxId: string
  timestamp: number
}

export interface SemanticStore {
  defs: Map<Hash, StoredDef>
  overlays: Map<Hash, PresentationOverlay>
  /// Logical definition id -> current Level 1 Core IR hash.
  heads: Map<DefId, Hash>
  /// Logical definition id -> canonical default snake_case name.
  defaultNames: Map<DefId, string>
  /// Ordered list of definition ids for UI listing.
  order: DefId[]
  history: CommitRecord[]
  nextCommitId: number
}

export function createEmptyStore(): SemanticStore {
  return {
    defs: new Map(),
    overlays: new Map(),
    heads: new Map(),
    defaultNames: new Map(),
    order: [],
    history: [],
    nextCommitId: 1,
  }
}

export function putDef(
  store: SemanticStore,
  defId: DefId,
  defaultName: string,
  body: CoreNode,
  type: CoreNode | null,
  overlay: PresentationOverlay,
  syntaxId = "seed",
  summary?: string,
): { layer: 0 | 1 | 2; hash: Hash; prevHash?: Hash | null } {
  const prevHash = store.heads.get(defId) ?? null
  const newHash = hashDef(body, type)

  if (!store.defaultNames.has(defId)) {
    store.defaultNames.set(defId, defaultName)
    store.order.push(defId)
  }

  if (prevHash === newHash) {
    const oldOv = store.overlays.get(newHash) ?? emptyOverlay()
    if (overlaysEqual(oldOv, overlay)) {
      return { layer: 0, hash: newHash, prevHash }
    }
    store.overlays.set(newHash, cloneOverlay(overlay))
    store.history.unshift({
      id: store.nextCommitId++,
      defId,
      layer: 2,
      coreHash: newHash,
      parentCoreHash: prevHash,
      summary: summary ?? `Updated presentation (doc/comments/params) on ${defaultName}`,
      syntaxId,
      timestamp: Date.now(),
    })
    return { layer: 2, hash: newHash, prevHash }
  }

  const tree = compileToDispTree(body, store)
  const stored: StoredDef = {
    hash: newHash,
    treeHash: tree.h,
    treeSize: countTreeNodes(tree),
    body,
    type,
    parentHash: prevHash,
    createdAt: Date.now(),
  }
  store.defs.set(newHash, stored)
  store.overlays.set(newHash, cloneOverlay(overlay))
  store.heads.set(defId, newHash)

  store.history.unshift({
    id: store.nextCommitId++,
    defId,
    layer: 1,
    coreHash: newHash,
    parentCoreHash: prevHash,
    summary: summary ?? (prevHash ? `Semantic update to ${defaultName}` : `Initial definition of ${defaultName}`),
    syntaxId,
    timestamp: Date.now(),
  })

  return { layer: 1, hash: newHash, prevHash }
}

// ── Live Core IR Evaluator (runs user-edited definitions in browser/Node!) ────

export type RuntimeVal =
  | { kind: "nat"; value: number }
  | { kind: "bool"; value: boolean }
  | { kind: "str"; value: string }
  | { kind: "list"; elems: RuntimeVal[] }
  | { kind: "pair"; fst: RuntimeVal; snd: RuntimeVal }
  | { kind: "rec"; fields: [string, RuntimeVal][] }
  | { kind: "clo"; body: CoreNode; env: RuntimeVal[] }
  | { kind: "prim"; hash: Hash; arity: number; args: RuntimeVal[] }

const PRIM_ARITY: Record<Hash, number> = {
  [PRIM.if]: 3,
  [PRIM.fix]: 1,
  [PRIM.add]: 2,
  [PRIM.sub]: 2,
  [PRIM.mul]: 2,
  [PRIM.eq]: 2,
  [PRIM.lt]: 2,
  [PRIM.succ]: 1,
  [PRIM.pred]: 1,
  [PRIM.is_zero]: 1,
  [PRIM.not]: 1,
  [PRIM.and]: 2,
  [PRIM.or]: 2,
  [PRIM.cons]: 2,
  [PRIM.is_nil]: 1,
  [PRIM.head]: 1,
  [PRIM.tail]: 1,
  [PRIM.pair]: 2,
  [PRIM.fst]: 1,
  [PRIM.snd]: 1,
}

export function evalCore(node: CoreNode, store: SemanticStore, env: RuntimeVal[] = [], budget = { steps: 10000 }): RuntimeVal {
  if (--budget.steps <= 0) throw new Error("Evaluation step budget exceeded (possible infinite loop)")
  switch (node.tag) {
    case "bvar": {
      const v = env[env.length - 1 - node.index]
      if (!v) throw new Error(`Unbound de Bruijn index ^${node.index}`)
      return v
    }
    case "lit":
      return node.kind === "nat" ? { kind: "nat", value: node.value } : { kind: "str", value: node.value }
    case "ref": {
      if (node.hash === PRIM.true) return { kind: "bool", value: true }
      if (node.hash === PRIM.false) return { kind: "bool", value: false }
      if (node.hash === PRIM.nil) return { kind: "list", elems: [] }
      if (node.hash.startsWith("#t.")) return { kind: "str", value: `<${PRIM_DEFAULT_NAMES[node.hash] ?? "Type"}>` }
      if (PRIM_ARITY[node.hash] !== undefined) {
        return { kind: "prim", hash: node.hash, arity: PRIM_ARITY[node.hash], args: [] }
      }
      const def = store.defs.get(node.hash)
      if (!def) throw new Error(`Unknown definition hash ${node.hash}`)
      return evalCore(def.body, store, [], budget)
    }
    case "lam":
      return { kind: "clo", body: node.body, env }
    case "let": {
      const val = evalCore(node.value, store, env, budget)
      return evalCore(node.body, store, [...env, val], budget)
    }
    case "rec":
      return { kind: "rec", fields: node.fields.map(([k, v]) => [k, evalCore(v, store, env, budget)]) }
    case "pi":
      return { kind: "str", value: "<Type>" }
    case "app": {
      // Lazy `if` short-circuit so recursive functions terminate!
      const ifParts = asIf(node)
      if (ifParts) {
        const c = evalCore(ifParts.cond, store, env, budget)
        if (c.kind !== "bool") throw new Error("Condition in `if` must evaluate to Bool")
        return evalCore(c.value ? ifParts.thenBr : ifParts.elseBr, store, env, budget)
      }
      // Lazy `fix` combinator: fix(lam(body)) evaluates body with a self-thunk closure
      if (node.fn.tag === "ref" && node.fn.hash === PRIM.fix && node.arg.tag === "lam") {
        const selfBody = node.arg.body
        if (selfBody.tag === "lam") {
          const selfEnv = [...env]
          const clo: RuntimeVal = { kind: "clo", body: selfBody.body, env: selfEnv }
          selfEnv.push(clo)
          return clo
        }
      }
      const fnVal = evalCore(node.fn, store, env, budget)
      const argVal = evalCore(node.arg, store, env, budget)
      return applyVal(fnVal, argVal, store, budget)
    }
  }
}

export function applyVal(fnVal: RuntimeVal, argVal: RuntimeVal, store: SemanticStore, budget: { steps: number }): RuntimeVal {
  if (--budget.steps <= 0) throw new Error("Evaluation step budget exceeded")
  if (fnVal.kind === "clo") {
    return evalCore(fnVal.body, store, [...fnVal.env, argVal], budget)
  }
  if (fnVal.kind === "prim") {
    const args = [...fnVal.args, argVal]
    if (args.length < fnVal.arity) {
      return { kind: "prim", hash: fnVal.hash, arity: fnVal.arity, args }
    }
    return runPrim(fnVal.hash, args, store, budget)
  }
  throw new Error(`Cannot apply non-function value (${fnVal.kind})`)
}

function asNat(v: RuntimeVal): number {
  if (v.kind !== "nat") throw new Error(`Expected Nat, got ${v.kind}`)
  return v.value
}
function asBool(v: RuntimeVal): boolean {
  if (v.kind !== "bool") throw new Error(`Expected Bool, got ${v.kind}`)
  return v.value
}
function asList(v: RuntimeVal): RuntimeVal[] {
  if (v.kind !== "list") throw new Error(`Expected List, got ${v.kind}`)
  return v.elems
}

function runPrim(h: Hash, args: RuntimeVal[], store: SemanticStore, budget: { steps: number }): RuntimeVal {
  switch (h) {
    case PRIM.add: return { kind: "nat", value: asNat(args[0]) + asNat(args[1]) }
    case PRIM.sub: return { kind: "nat", value: Math.max(0, asNat(args[0]) - asNat(args[1])) }
    case PRIM.mul: return { kind: "nat", value: asNat(args[0]) * asNat(args[1]) }
    case PRIM.eq: return { kind: "bool", value: formatVal(args[0]) === formatVal(args[1]) }
    case PRIM.lt: return { kind: "bool", value: asNat(args[0]) < asNat(args[1]) }
    case PRIM.succ: return { kind: "nat", value: asNat(args[0]) + 1 }
    case PRIM.pred: return { kind: "nat", value: Math.max(0, asNat(args[0]) - 1) }
    case PRIM.is_zero: return { kind: "bool", value: asNat(args[0]) === 0 }
    case PRIM.not: return { kind: "bool", value: !asBool(args[0]) }
    case PRIM.and: return { kind: "bool", value: asBool(args[0]) && asBool(args[1]) }
    case PRIM.or: return { kind: "bool", value: asBool(args[0]) || asBool(args[1]) }
    case PRIM.cons: return { kind: "list", elems: [args[0], ...asList(args[1])] }
    case PRIM.is_nil: return { kind: "bool", value: asList(args[0]).length === 0 }
    case PRIM.head: {
      const xs = asList(args[0])
      if (xs.length === 0) throw new Error("head of empty list")
      return xs[0]
    }
    case PRIM.tail: return { kind: "list", elems: asList(args[0]).slice(1) }
    case PRIM.pair: return { kind: "pair", fst: args[0], snd: args[1] }
    case PRIM.fst: {
      if (args[0].kind !== "pair") throw new Error("fst expects pair")
      return args[0].fst
    }
    case PRIM.snd: {
      if (args[0].kind !== "pair") throw new Error("snd expects pair")
      return args[0].snd
    }
    case PRIM.if: return asBool(args[0]) ? args[1] : args[2]
    case PRIM.fix: {
      const f = args[0]
      if (f.kind !== "clo") throw new Error("fix expects closure")
      const selfEnv = [...f.env]
      const self: RuntimeVal = { kind: "clo", body: f.body, env: selfEnv }
      selfEnv.push(self)
      return applyVal(f, self, store, budget)
    }
    default: throw new Error(`Unknown prim ${h}`)
  }
}

export function formatVal(v: RuntimeVal): string {
  switch (v.kind) {
    case "nat": return String(v.value)
    case "bool": return v.value ? "true" : "false"
    case "str": return JSON.stringify(v.value)
    case "list": return `[${v.elems.map(formatVal).join(", ")}]`
    case "pair": return `(${formatVal(v.fst)}, ${formatVal(v.snd)})`
    case "rec": return `{ ${v.fields.map(([k, val]) => `${k}: ${formatVal(val)}`).join(", ")} }`
    case "clo": return "<fn>"
    case "prim": return `<prim ${PRIM_DEFAULT_NAMES[v.hash] ?? v.hash}>`
  }
}

// ── Seed Demo Store ───────────────────────────────────────────────────────────

export interface SampleEvalCase {
  defId: DefId
  label: string
  args: CoreNode[]
}

export function createDemoStore(): { store: SemanticStore; samples: SampleEvalCase[] } {
  const store = createEmptyStore()

  // 1. inc : Nat -> Nat := \n -> n + 1
  const incBody = lam(apps(ref(PRIM.add), bvar(0), natLit(1)))
  const incType = pi(ref(PRIM.Nat), ref(PRIM.Nat))
  const { hash: incHash } = putDef(store, "inc", "inc", incBody, incType, {
    doc: "Increment a natural number by one",
    binderNames: { "val": "n" },
    comments: {},
    pipeHints: {},
  })

  // 2. double : Nat -> Nat := \n -> n * 2
  const dblBody = lam(apps(ref(PRIM.mul), bvar(0), natLit(2)))
  const dblType = pi(ref(PRIM.Nat), ref(PRIM.Nat))
  const { hash: dblHash } = putDef(store, "double", "double", dblBody, dblType, {
    doc: "Double a natural number",
    binderNames: { "val": "n" },
    comments: {},
    pipeHints: {},
  })

  // 3. add : Nat -> Nat -> Nat := fix(\self a b -> if is_zero(a) then b else succ(self(nat_pred(a), b)))
  const addBody = app(
    ref(PRIM.fix),
    lam(
      lam(
        lam(
          mkIf(
            app(ref(PRIM.is_zero), bvar(1)),
            bvar(0),
            app(ref(PRIM.succ), apps(bvar(2), app(ref(PRIM.pred), bvar(1)), bvar(0))),
          ),
        ),
      ),
    ),
  )
  const addType = pi(ref(PRIM.Nat), pi(ref(PRIM.Nat), ref(PRIM.Nat)))
  putDef(store, "add", "add", addBody, addType, {
    doc: "Recursive Peano addition over Nat",
    binderNames: { "val.arg": "add", "val.arg.0": "a", "val.arg.0.0": "b" },
    comments: {},
    pipeHints: {},
  })

  // 4. fact : Nat -> Nat := fix(\self n -> if n == 0 then 1 else let prev = self(n - 1) in n * prev)
  const factBody = app(
    ref(PRIM.fix),
    lam(
      lam(
        mkIf(
          apps(ref(PRIM.eq), bvar(0), natLit(0)),
          natLit(1),
          letBind(
            app(bvar(1), apps(ref(PRIM.sub), bvar(0), natLit(1))),
            apps(ref(PRIM.mul), bvar(1), bvar(0)),
          ),
        ),
      ),
    ),
  )
  const factType = pi(ref(PRIM.Nat), ref(PRIM.Nat))
  putDef(store, "fact", "fact", factBody, factType, {
    doc: "Factorial using a local let-binding and infix arithmetic",
    binderNames: { "val.arg": "fact", "val.arg.0": "n", "val.arg.0.0.arg": "prev" },
    comments: {},
    pipeHints: {},
  })

  // 5. pipeline_demo : Nat -> Nat := \x -> let base = x + 3 in inc(double(base))
  const pipeBody = lam(
    letBind(
      apps(ref(PRIM.add), bvar(0), natLit(3)),
      app(ref(incHash), app(ref(dblHash), bvar(0))),
    ),
  )
  const pipeType = pi(ref(PRIM.Nat), ref(PRIM.Nat))
  putDef(store, "pipeline_demo", "pipeline_demo", pipeBody, pipeType, {
    doc: "Chain of unary calls (renders as |> pipeline when pipe syntax is enabled!)",
    binderNames: { "val": "x", "val.0": "base" },
    comments: {},
    pipeHints: { "val.0.body": true },
  })

  // 6. poly_id : (A : Type) -> A -> A := \A x -> x
  const polyIdBody = lam(lam(bvar(0)))
  const polyIdType = pi(ref(PRIM.Type), pi(bvar(0), bvar(1)))
  putDef(store, "poly_id", "poly_id", polyIdBody, polyIdType, {
    doc: "Polymorphic identity function with dependent Pi type",
    binderNames: { "val": "A", "val.0": "x", "ty": "A", "ty.1": "x" },
    comments: {},
    pipeHints: {},
  })

  // 7. make_point : Nat -> Nat -> Type := \x y -> let total = x + y in { x = x, y = y, sum = total }
  const ptBody = lam(
    lam(
      letBind(
        apps(ref(PRIM.add), bvar(1), bvar(0)),
        rec([
          ["x", bvar(2)],
          ["y", bvar(1)],
          ["sum", bvar(0)],
        ]),
      ),
    ),
  )
  const ptType = pi(ref(PRIM.Nat), pi(ref(PRIM.Nat), ref(PRIM.Type)))
  putDef(store, "make_point", "make_point", ptBody, ptType, {
    doc: "Constructs a labeled 2D point record with precomputed sum",
    binderNames: { "val": "x", "val.0": "y", "val.0.0": "total" },
    comments: {},
    pipeHints: {},
  })

  // 8. map_double : List(Nat) -> List(Nat) := fix(\self xs -> if is_nil(xs) then [] else cons(double(head(xs)), self(tail(xs))))
  const mapBody = app(
    ref(PRIM.fix),
    lam(
      lam(
        mkIf(
          app(ref(PRIM.is_nil), bvar(0)),
          ref(PRIM.nil),
          apps(
            ref(PRIM.cons),
            app(ref(dblHash), app(ref(PRIM.head), bvar(0))),
            app(bvar(1), app(ref(PRIM.tail), bvar(0))),
          ),
        ),
      ),
    ),
  )
  const mapType = pi(app(ref(PRIM.List), ref(PRIM.Nat)), app(ref(PRIM.List), ref(PRIM.Nat)))
  putDef(store, "map_double", "map_double", mapBody, mapType, {
    doc: "Recursively doubles every element of a Nat list",
    binderNames: { "val.arg": "map_double", "val.arg.0": "xs" },
    comments: {},
    pipeHints: {},
  })

  const samples: SampleEvalCase[] = [
    { defId: "inc", label: "inc(41)", args: [natLit(41)] },
    { defId: "double", label: "double(21)", args: [natLit(21)] },
    { defId: "add", label: "add(4, 5)", args: [natLit(4), natLit(5)] },
    { defId: "fact", label: "fact(5)", args: [natLit(5)] },
    { defId: "pipeline_demo", label: "pipeline_demo(4)", args: [natLit(4)] },
    { defId: "poly_id", label: "poly_id(Nat, 99)", args: [ref(PRIM.Nat), natLit(99)] },
    { defId: "make_point", label: "make_point(3, 4)", args: [natLit(3), natLit(4)] },
    { defId: "map_double", label: "map_double([1, 2, 3, 4])", args: [mkListLit([natLit(1), natLit(2), natLit(3), natLit(4)])] },
  ]

  return { store, samples }
}
