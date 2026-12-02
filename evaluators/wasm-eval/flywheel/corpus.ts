// Layer 4: General Whole-`lib/` Target Discovery, Profiler Ranking (`profileLabel`/`profileReport`),
// Automatic Type-Driven Input Synthesis, and Joint Approximation Tower Builder (`L_0 <= L_1 <= L`).

import { readFileSync } from "node:fs"
import { dirname, join, relative, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram, type ParseItemStats } from "../../../src/compile.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { U64_MAX, treeBuilder, type WFunc } from "./ast.js"
import type { Archive } from "./archive.js"
import { errScore, okScore, type Score, type TowerLevel } from "./score.js"
import { v8Module, v8TreeModule } from "./verifier.js"
import type { ProblemView } from "./workers.js"

const REPO = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..")

export type ParamKind =
  | "Nat"
  | "List"
  | "Bool"
  | "Option"
  | "Result"
  | "Ordering"
  | "U64"
  | "Tree"
  | "FnUnary"
  | "FnPred"
  | "FnBin"
  | "FnOpt"
  | "FnList"
  | "FnRes"
  | "Fn"

export type DefCategory = "first-order-tree" | "first-order-u64" | "higher-order-tree" | "higher-order" | "const-or-type"

export interface ClosurePool {
  unary: number[]
  pred: number[]
  bin: number[]
  opt: number[]
  list: number[]
  res: number[]
}

export interface DiscoveredDef {
  name: string
  file: string
  handle: number
  arity: number
  category: DefCategory
  paramTypes: ParamKind[]
  retType: ParamKind
  typeSig: string
  dispSource: string
  inclusiveSteps: number
  selfSteps: number
  memoHits: number
  memoMisses: number
  closures?: ClosurePool
}

export interface CorpusDiscovery {
  defs: DiscoveredDef[]
  eligible: DiscoveredDef[]
  eligibleHigherOrder: DiscoveredDef[]
  deferredHigherOrder: DiscoveredDef[]
  skippedConsts: DiscoveredDef[]
  totalProfileSteps: number
  closures: ClosurePool
}

// ---- Source signature & body extraction

interface ParsedDecl {
  name: string
  typeSig: string
  dispSource: string
}

function expandBraceBinders(part: string): string[] {
  const t = part.trim()
  if (!(t.startsWith("{") && t.endsWith("}"))) return [t]
  const inner = t.slice(1, -1)
  const items: string[] = []
  let depth = 0
  let cur = ""
  for (let i = 0; i < inner.length; i++) {
    const ch = inner[i]
    if (ch === "(" || ch === "{" || ch === "[") depth++
    else if (ch === ")" || ch === "}" || ch === "]") depth = Math.max(0, depth - 1)
    if (depth === 0 && ch === ",") {
      if (cur.trim()) items.push(`{${cur.trim()}}`)
      cur = ""
      continue
    }
    cur += ch
  }
  if (cur.trim()) items.push(`{${cur.trim()}}`)
  return items.length > 0 ? items : [t]
}

function splitTopLevelArrows(sig: string): string[] {
  // Strip outer `Implicit({A} => ...)` wrappers
  let s = sig.trim()
  while (/^Implicit\s*\(\s*\{[^}]+\}\s*=>/.test(s) && s.endsWith(")")) {
    const idx = s.indexOf("=>")
    s = s.slice(idx + 2, -1).trim()
  }
  const rawParts: string[] = []
  let depth = 0
  let cur = ""
  for (let i = 0; i < s.length; i++) {
    const ch = s[i]
    if (ch === "(" || ch === "{" || ch === "[") depth++
    else if (ch === ")" || ch === "}" || ch === "]") depth = Math.max(0, depth - 1)
    if (depth === 0 && ch === "-" && s[i + 1] === ">") {
      rawParts.push(cur.trim())
      cur = ""
      i++
      continue
    }
    cur += ch
  }
  if (cur.trim()) rawParts.push(cur.trim())
  if (rawParts.length <= 1) return rawParts
  // Expand multi-binder param groups `{a : Nat, b : Nat} -> Nat` into `["{a : Nat}", "{b : Nat}", "Nat"]`
  const params = rawParts.slice(0, -1).flatMap(expandBraceBinders)
  return [...params, rawParts[rawParts.length - 1]]
}

function classifyTypeAtom(raw: string): ParamKind {
  let t = raw.trim()
  // `{x : Nat}` -> `Nat`
  if (t.startsWith("{") && t.endsWith("}")) {
    const col = t.indexOf(":")
    if (col >= 0) t = t.slice(col + 1, -1).trim()
  }
  if (t.startsWith("(") && t.endsWith(")")) t = t.slice(1, -1).trim()
  // Container of functions (e.g. `List(Tree -> Tree)`, `Option(Tree -> Tree)`): exotic higher-order
  if ((t.startsWith("List(") || t.startsWith("Option(") || t.startsWith("Result(")) && t.includes("->")) return "Fn"
  if (t.includes("->")) {
    const parts = splitTopLevelArrows(t)
    if (parts.length === 3 && !parts.some(p => p.includes("->"))) return "FnBin"
    if (parts.length === 2 && !parts[0].includes("->")) {
      const r = parts[1].trim()
      if (r === "Bool") return "FnPred"
      if (r.startsWith("Option")) return "FnOpt"
      if (r.startsWith("List") || r === "LT") return "FnList"
      if (r.startsWith("Result")) return "FnRes"
      if (!r.includes("->")) return "FnUnary"
    }
    return "Fn"
  }
  if (t === "Nat" || t.startsWith("Nat ")) return "Nat"
  if (t === "Bool" || t === "Bit") return "Bool"
  if (t === "U64") return "U64"
  if (t === "Ordering") return "Ordering"
  if (t.startsWith("List") || t === "LT" || t.startsWith("NonEmpty")) return "List"
  if (t.startsWith("Option")) return "Option"
  if (t.startsWith("Result")) return "Result"
  return "Tree"
}

const SUPPORTED_FN_KINDS = new Set<ParamKind>(["FnUnary", "FnPred", "FnBin", "FnOpt", "FnList", "FnRes"])
export const isHigherOrderParam = (k: ParamKind): boolean => k === "Fn" || SUPPORTED_FN_KINDS.has(k)

function stripLeadingModifier(line: string): string {
  let s = line.trimStart()
  for (let pass = 0; pass < 4; pass++) {
    if (s.startsWith("raw ")) { s = s.slice(4).trimStart(); continue }
    if (s.startsWith("guard(")) {
      let depth = 0
      let found = false
      for (let i = 5; i < s.length; i++) {
        if (s[i] === "(") depth++
        else if (s[i] === ")") {
          depth--
          if (depth === 0) { s = s.slice(i + 1).trimStart(); found = true; break }
        }
      }
      if (found) continue
    }
    if (s.startsWith("rec ")) { s = s.slice(4).trimStart(); continue }
    break
  }
  return s
}

function unwrapTopLevelRawBlocks(rawLines: string[]): string[] {
  const out: string[] = []
  let inRaw = false
  for (const line of rawLines) {
    if (!inRaw && line.trim() === "raw {") { inRaw = true; continue }
    if (inRaw && line === "}") { inRaw = false; continue }
    if (inRaw) out.push(line.startsWith("\t") ? line.slice(1) : line.startsWith("  ") ? line.slice(2) : line)
    else out.push(line)
  }
  return out
}

function extractDeclsFromSource(filePath: string): Map<string, ParsedDecl> {
  const text = readFileSync(filePath, "utf8")
  const lines = unwrapTopLevelRawBlocks(text.split(/\r?\n/))
  const map = new Map<string, ParsedDecl>()
  const helpers = new Map<string, string>()
  const declRe = /^([A-Za-z][A-Za-z0-9_.]*)\s*(::|:|:=)\s*(.*)$/
  const letRe = /^let\s+(?:rec\s+)?([A-Za-z][A-Za-z0-9_]*)\b/
  for (let i = 0; i < lines.length; i++) {
    const rawLine = lines[i]
    if (/^\s/.test(rawLine)) continue
    // Collect indented continuation lines up to next top-level line
    const block = [rawLine]
    let j = i + 1
    while (j < lines.length && (lines[j].startsWith("\t") || lines[j].startsWith("  ") || lines[j].trim() === "")) {
      if (lines[j].trim() === "" && (j + 1 >= lines.length || !/^\s/.test(lines[j + 1]))) break
      block.push(lines[j])
      j++
    }
    const full = block.join("\n").trim()
    const lm = rawLine.match(letRe)
    if (lm) {
      helpers.set(lm[1], full)
      continue
    }
    const stripped = stripLeadingModifier(rawLine)
    const m = stripped.match(declRe)
    if (!m) continue
    const name = m[1]
    const fullStripped = stripLeadingModifier(full)
    let typeSig = ""
    if (m[2] === ":" || m[2] === "::") {
      const assignIdx = fullStripped.indexOf(":=")
      const colonIdx = fullStripped.indexOf(m[2])
      if (assignIdx > colonIdx) typeSig = fullStripped.slice(colonIdx + m[2].length, assignIdx).trim()
    }
    // Include any local `let` helper referenced directly by this def (e.g. `nat_mul_spec`)
    const rhs = fullStripped.includes(":=") ? fullStripped.slice(fullStripped.indexOf(":=") + 2).trim() : ""
    const helperSrc = helpers.get(rhs)
    const dispSource = helperSrc ? `${helperSrc}\n${full}` : full
    map.set(name, { name, typeSig, dispSource })
  }
  return map
}

export const DEFAULT_LIB_MODULES = [
  "lib/nat.disp",
  "lib/list.disp",
  "lib/option.disp",
  "lib/result.disp",
  "lib/cmp.disp",
]

/// Discover top-level definitions across `moduleFiles`, profile them on `workloadFile` (or an
/// automatic probe workload) using `session.profileLabel` / `profileReport`, and rank by hotness.
export function discoverAndProfileCorpus(
  session: WasmEvalSession,
  moduleFiles: readonly string[] = DEFAULT_LIB_MODULES,
  workloadSource?: string,
): CorpusDiscovery {
  const absFiles = moduleFiles.map(f => resolve(REPO, f))
  const sourceDecls = new Map<string, { file: string; decl: ParsedDecl }>()
  for (const abs of absFiles) {
    const rel = relative(REPO, abs)
    for (const [name, decl] of extractDeclsFromSource(abs)) {
      sourceDecls.set(name, { file: rel, decl })
    }
  }

  const centres: string[] = ["(no definition)"]
  const nameToCentre = new Map<string, number>()
  const labelled = new Set<number>()
  const handleByName = new Map<string, number>()
  const arityByName = new Map<string, number>()

  const onParseItem = (item: ParseItemStats) => {
    if ((item.kind !== "let" && item.kind !== "field") || !item.name || item.tree === undefined) return
    if (item.name === "wait") return
    const h = item.tree as unknown as number
    handleByName.set(item.name, h)
    if (item.arity !== undefined) arityByName.set(item.name, item.arity)
    if (sourceDecls.has(item.name) && !labelled.has(h) && session.profileLabel) {
      labelled.add(h)
      const c = centres.length
      session.profileLabel(h, c, item.arity ?? 1)
      centres.push(item.name)
      nameToCentre.set(item.name, c)
    }
  }

  const opens = [`open use "${resolve(REPO, "lib/kernel/prelude.disp")}"`, ...absFiles.map(f => `open use "${f}"`)].join("\n")
  const defaultWork = `
_p1 := Nat.add(80, 60)
_p2 := Nat.mul(18, 15)
_p3 := Nat.dbl(80)
_p4 := Nat.saturating_sub(90, 45)
_p5 := Nat.min(50, 70)
_p6 := Nat.max(50, 70)
_p7 := Nat.le(40, 60)
_p8 := Nat.lt(40, 60)
_p9 := List.rev([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16])
_p10 := List.append([1, 2, 3, 4, 5, 6, 7, 8], [9, 10, 11, 12])
_p11 := List.len([1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12])
_p12 := List.take([1, 2, 3, 4, 5, 6, 7, 8, 9, 10], 5)
_p13 := List.skip([1, 2, 3, 4, 5, 6, 7, 8, 9, 10], 5)
_p14 := List.last([1, 2, 3, 4, 5, 6, 7, 8])
_p15 := List.get([1, 2, 3, 4, 5, 6, 7, 8], 5)
_p16 := Option.unwrap_or(Some(7), 0)
_p17 := Option.unwrap_or(None, 7)
_p18 := List.map([1, 2, 3, 4, 5, 6, 7, 8], succ)
_p19 := List.filter([0, 1, 2, 3, 4, 5, 6, 7], {n} => Nat.le(3, n))
_p20 := List.fold([1, 2, 3, 4, 5, 6, 7, 8], 0, Nat.add)
_p21 := List.any([1, 2, 3, 4, 5, 6, 7, 8], is_zero)
_p22 := List.all([1, 2, 3, 4, 5, 6, 7, 8], {n} => Nat.le(1, n))
_p23 := List.find([1, 2, 3, 4, 5, 6, 7, 8], {n} => Nat.le(5, n))
_p24 := Option.map(Some(7), succ)
_p25 := Result.map(Ok(7), succ)
`
  const hoClosuresSrc = `
_ho_succ := succ
_ho_dbl := Nat.dbl
_ho_id := {x} => x
_ho_is_zero := is_zero
_ho_ge2 := {n} => Nat.le(2, n)
_ho_lt2 := {n} => Nat.lt(n, 2)
_ho_add := Nat.add
_ho_max := Nat.max
_ho_opt_nz := {n} => if (is_zero(n)) { None } else { Some(succ(n)) }
_ho_opt_all := {x} => Some(succ(x))
_ho_list_dup := {x} => [x, succ(x)]
_ho_list_nz := {n} => if (is_zero(n)) { [] } else { [n] }
_ho_res_nz := {n} => if (is_zero(n)) { Err(0) } else { Ok(succ(n)) }
_ho_res_ok := {x} => Ok(succ(x))
`
  const driver = `${opens}\n${hoClosuresSrc}\n${workloadSource ?? defaultWork}\n`
  const decls = parseProgram(driver, resolve(REPO, "lib/_corpus_driver.disp"), {
    session: session as never,
    onItem: onParseItem,
  }) as unknown as { kind: string; name: string; tree: number }[]
  for (const d of decls) if (d.kind === "Def" && d.name && !handleByName.has(d.name)) handleByName.set(d.name, d.tree)

  const getH = (n: string): number[] => {
    const h = handleByName.get(n)
    return h !== undefined ? [h] : []
  }
  const closures: ClosurePool = {
    unary: [...getH("_ho_succ"), ...getH("_ho_dbl"), ...getH("_ho_id")],
    pred: [...getH("_ho_is_zero"), ...getH("_ho_ge2"), ...getH("_ho_lt2")],
    bin: [...getH("_ho_add"), ...getH("_ho_max")],
    opt: [...getH("_ho_opt_nz"), ...getH("_ho_opt_all")],
    list: [...getH("_ho_list_dup"), ...getH("_ho_list_nz")],
    res: [...getH("_ho_res_nz"), ...getH("_ho_res_ok")],
  }

  const flat = session.profileReport?.() ?? []
  const totalProfileSteps = (session.stats?.()?.steps ?? 0) as number

  const defs: DiscoveredDef[] = []
  for (const [name, { file, decl }] of sourceDecls.entries()) {
    const handle = handleByName.get(name)
    if (handle === undefined) continue
    const sigParts = decl.typeSig ? splitTopLevelArrows(decl.typeSig) : []
    const c = nameToCentre.get(name) ?? 0
    const inclusiveSteps = c ? (flat[4 * c] ?? 0) : 0
    const selfSteps = c ? (flat[4 * c + 1] ?? 0) : 0
    const memoHits = c ? (flat[4 * c + 2] ?? 0) : 0
    const memoMisses = c ? (flat[4 * c + 3] ?? 0) : 0

    if (sigParts.length <= 1 || decl.typeSig.trim() === "Type" || sigParts[sigParts.length - 1] === "Type") {
      defs.push({
        name, file, handle, arity: 0, category: "const-or-type",
        paramTypes: [], retType: "Tree", typeSig: decl.typeSig, dispSource: decl.dispSource,
        inclusiveSteps, selfSteps, memoHits, memoMisses,
      })
      continue
    }
    const paramTypes = sigParts.slice(0, -1).map(classifyTypeAtom)
    const retType = classifyTypeAtom(sigParts[sigParts.length - 1])
    const arity = paramTypes.length
    let category: DefCategory
    if (retType === "Fn" || paramTypes.includes("Fn")) category = "higher-order"
    else if (paramTypes.some(p => SUPPORTED_FN_KINDS.has(p))) category = "higher-order-tree"
    else if (paramTypes.every(p => p === "U64") && retType === "U64") category = "first-order-u64"
    else category = "first-order-tree"

    defs.push({
      name, file, handle, arity, category, paramTypes, retType,
      typeSig: decl.typeSig, dispSource: decl.dispSource,
      inclusiveSteps, selfSteps, memoHits, memoMisses,
      closures: category === "higher-order-tree" ? closures : undefined,
    })
  }

  defs.sort((a, b) => b.selfSteps - a.selfSteps || b.inclusiveSteps - a.inclusiveSteps || a.name.localeCompare(b.name))
  return {
    defs,
    eligible: defs.filter(
      d => d.category === "first-order-tree" || d.category === "first-order-u64" || d.category === "higher-order-tree",
    ),
    eligibleHigherOrder: defs.filter(d => d.category === "higher-order-tree"),
    deferredHigherOrder: defs.filter(d => d.category === "higher-order"),
    skippedConsts: defs.filter(d => d.category === "const-or-type"),
    totalProfileSteps,
    closures,
  }
}

// ---- Automatic Type-Driven Input Synthesis

export interface TreeInputSet {
  quick: number[][]
  probes: number[][]
  grid: number[][]
  workload: number[][]
  describe: (args: number[]) => string
}

function genValuesForType(
  session: WasmEvalSession,
  kind: ParamKind,
  tier: "small" | "large",
  closures?: ClosurePool,
  natSafe = false,
): number[] {
  const b = treeBuilder(session)
  const trueH = b.leaf, falseH = session.stem(b.leaf)
  const someTag = b.str("Some"), noneTag = b.str("None")
  const okTag = b.str("Ok"), errTag = b.str("Err")
  const lessTag = b.str("Less"), eqTag = b.str("Equal"), gtTag = b.str("Greater")

  if (kind === "FnUnary") return closures?.unary.length ? closures.unary : [b.leaf]
  if (kind === "FnPred") return closures?.pred.length ? closures.pred : [b.leaf]
  if (kind === "FnBin") return closures?.bin.length ? closures.bin : [b.leaf]
  if (kind === "FnOpt") return closures?.opt.length ? closures.opt : [b.leaf]
  if (kind === "FnList") return closures?.list.length ? closures.list : [b.leaf]
  if (kind === "FnRes") return closures?.res.length ? closures.res : [b.leaf]

  if (tier === "large") {
    switch (kind) {
      case "Nat": return [b.nat(25), b.nat(35), b.nat(18)]
      case "List": return [
        b.list(Array.from({ length: 40 }, (_, i) => b.nat(i % 7))),
        b.list(Array.from({ length: 30 }, (_, i) => b.nat(i % 5))),
        b.list(Array.from({ length: 50 }, (_, i) => b.nat(i % 4))),
      ]
      case "Bool": return [trueH, falseH, trueH]
      case "Option": return [b.pair(someTag, b.nat(20)), b.pair(noneTag, b.leaf), b.pair(someTag, b.nat(10))]
      case "Result": return [b.pair(okTag, b.nat(20)), b.pair(errTag, b.nat(3)), b.pair(okTag, b.nat(10))]
      case "Ordering": return [lessTag, eqTag, gtTag]
      default:
        return natSafe
          ? [b.nat(0), b.nat(5), b.nat(12)]
          : [b.nat(20), b.list([b.nat(1), b.nat(2), b.nat(3)]), b.pair(b.nat(5), b.nat(9))]
    }
  }
  switch (kind) {
    case "Nat": return [0, 1, 2, 3, 5, 7, 10].map(n => b.nat(n))
    case "Bool": return [trueH, falseH]
    case "List": {
      const base = [
        b.list([]),
        b.list([b.nat(0)]),
        b.list([b.nat(1)]),
        b.list([b.nat(2), b.nat(0)]),
        b.list([b.nat(1), b.nat(3), b.nat(2)]),
        b.list([b.nat(4), b.nat(1), b.nat(2), b.nat(0), b.nat(3)]),
      ]
      if (!natSafe) base.push(b.list([falseH, trueH, b.pair(b.nat(1), b.nat(2))]))
      return base
    }
    case "Option":
      return natSafe
        ? [b.pair(noneTag, b.leaf), b.pair(someTag, b.nat(0)), b.pair(someTag, b.nat(1)), b.pair(someTag, b.nat(3))]
        : [b.pair(noneTag, b.leaf), b.pair(someTag, b.nat(0)), b.pair(someTag, b.nat(3)), b.pair(someTag, trueH)]
    case "Result": return [b.pair(errTag, b.nat(0)), b.pair(okTag, b.nat(0)), b.pair(okTag, b.nat(1)), b.pair(okTag, b.nat(4)), b.pair(errTag, b.nat(2))]
    case "Ordering": return [lessTag, eqTag, gtTag]
    default:
      return natSafe
        ? [b.nat(0), b.nat(1), b.nat(3)]
        : [b.leaf, falseH, b.nat(1), b.nat(3), b.pair(falseH, b.nat(2)), b.list([b.nat(1), b.nat(2)])]
  }
}

export function autoTreeInputs(
  session: WasmEvalSession,
  paramTypes: readonly ParamKind[],
  closures?: ClosurePool,
): TreeInputSet {
  const b = treeBuilder(session)
  const natSafe = paramTypes.some(p => SUPPORTED_FN_KINDS.has(p))
  const smallPools = paramTypes.map(k => genValuesForType(session, k, "small", closures, natSafe))
  const largePools = paramTypes.map(k => genValuesForType(session, k, "large", closures, natSafe))

  const cartesian = (pools: number[][], cap: number): number[][] => {
    let acc: number[][] = [[]]
    for (const p of pools) {
      const next: number[][] = []
      for (const prefix of acc) {
        for (const v of p) {
          next.push([...prefix, v])
          if (next.length >= cap) break
        }
        if (next.length >= cap) break
      }
      acc = next
    }
    return acc
  }

  const all = cartesian(smallPools, 64)
  // Pick 3 diverse quick probes (edges + nontrivial case)
  const quick: number[][] = []
  if (all.length > 0) quick.push(all[0])
  if (all.length > 3) quick.push(all[Math.floor(all.length / 2)])
  if (all.length > 1) quick.push(all[all.length - 1])
  const probes = all.slice(0, 16)
  const grid = all
  const workload = Array.from({ length: 3 }, (_, i) => largePools.map(p => p[i % p.length]))

  const fmtHandle = (h: number, k: ParamKind): string => {
    if (k === "Nat") { const n = b.readNat(h); if (n !== null) return String(n) }
    if (k === "Bool") {
      const c = session.classify!(h)
      if (c.tag === "leaf") return "true"
      if (c.tag === "stem" && session.classify!(c.child).tag === "leaf") return "false"
    }
    if (k === "List") {
      const xs = b.readList(h)
      if (xs) return `[${xs.map(x => b.readNat(x) ?? "#").join(",")}]`
    }
    return `h#${h}`
  }
  const describe = (args: number[]) => `(${args.map((h, i) => fmtHandle(h, paramTypes[i] ?? "Tree")).join(", ")})`
  return { quick, probes, grid, workload, describe }
}

// ---- Joint Approximation Tower Builder for any discovered first-order tree `lib/` def

function applyDisp(session: WasmEvalSession, fnHandle: number, args: number[]): number {
  return args.reduce((acc, a) => session.apply(acc, a), fnHandle)
}

export function buildLibProblemView(
  session: WasmEvalSession,
  def: DiscoveredDef,
  archive: Archive,
  opts: { fuel?: number; reps?: number } = {},
): ProblemView {
  const fuel = opts.fuel ?? 200_000
  const reps = opts.reps ?? 50
  const b = treeBuilder(session)
  const inputs = autoTreeInputs(session, def.paramTypes, def.closures)

  // Compute reference answers from the disp spec once & cache them
  const expectCache = new Map<string, number>()
  const expect = (args: number[]): number => {
    const key = args.join(",")
    let h = expectCache.get(key)
    if (h === undefined) {
      h = applyDisp(session, def.handle, args)
      expectCache.set(key, h)
    }
    return h
  }
  for (const a of inputs.grid) expect(a)

  // Measure baseline disp spec cost (mean ns on workload, memo cleared)
  let specNsTotal = 0
  for (const a of inputs.workload) {
    ;(session as unknown as { clearCaches(): void }).clearCaches()
    const t0 = performance.now()
    applyDisp(session, def.handle, a)
    specNsTotal += (performance.now() - t0) * 1e6
  }
  const baselineScore: Score = Math.max(1, specNsTotal / inputs.workload.length)

  // Track dynamic CEGIS concrete input handles for tightening L_0 across workers
  const cegisArgs: number[][] = []
  const rememberCegis = (args: number[]) => {
    const key = args.join(",")
    if (!cegisArgs.some(x => x.join(",") === key)) cegisArgs.push(args)
  }

  // L_0: Static lower + CEGIS counterexamples + 3 quick probes (fast refuter, ~50µs)
  const L0: TowerLevel<WFunc> = {
    name: "L0-quick",
    exactLowerBound: false,
    async evaluate(cand) {
      const prog = b.func(cand)
      // Must be statically typed enough for Cranelift/V8 emission
      const bytes = session.wasmEmitBytes(prog)
      if (!bytes) return errScore("L0-quick", "lower", "stack heights or slot types not static (Cranelift/V8 declined)")
      let ops = 0
      for (const args of [...cegisArgs, ...inputs.quick]) {
        const exp = expect(args)
        const m = session.wasmMeasureTree(prog, args, [], fuel, 1)
        if (!m) return errScore("L0-quick", "lower", "wasmMeasureTree rejected program")
        if (m.jitError) return errScore("L0-quick", "lower", `Cranelift JIT failed: ${m.jitError}`)
        if (m.status !== "Done" || !session.equal!(m.valueHandle, exp) || m.agree !== true) {
          rememberCegis(args)
          return errScore("L0-quick", "counterexample", `disagreed on ${inputs.describe(args)}`, {
            args: inputs.describe(args),
            expected: `h#${exp}`,
            got: m.status === "Done" ? `h#${m.valueHandle}` : m.status,
            status: m.status,
          })
        }
        ops += m.ops
      }
      return okScore(ops / Math.max(inputs.quick.length, 1), "L0-quick", { ops })
    },
  }

  // L_1: Full grid (graded + Cranelift) + V8 `env.t_*` differential check + real hardware ns on workload
  const L1: TowerLevel<WFunc> = {
    name: "L1-grid+v8+jit",
    exactLowerBound: true,
    async evaluate(cand) {
      const prog = b.func(cand)
      for (const args of inputs.grid) {
        const exp = expect(args)
        const m = session.wasmMeasureTree(prog, args, [], fuel, 1)
        if (!m || m.status !== "Done" || !session.equal!(m.valueHandle, exp) || m.agree !== true) {
          rememberCegis(args)
          return errScore("L1-grid+v8+jit", "counterexample", `grid disagreed on ${inputs.describe(args)}`, {
            args: inputs.describe(args),
            expected: `h#${exp}`,
            got: m ? (m.status === "Done" ? `h#${m.valueHandle}` : m.status) : "null",
            status: m?.status ?? "Error",
          })
        }
      }
      const bytes = session.wasmEmitBytes(prog)
      if (!bytes) return errScore("L1-grid+v8+jit", "lower", "no .wasm bytes")
      const v8 = await v8TreeModule(session, bytes)
      for (const args of inputs.probes) {
        const exp = expect(args)
        const r = v8.run(args)
        if (r.status !== "Done" || !session.equal!(r.handle, exp)) {
          rememberCegis(args)
          return errScore("L1-grid+v8+jit", "counterexample", `V8 disagreed on ${inputs.describe(args)}`, {
            args: inputs.describe(args),
            expected: `h#${exp}`,
            got: r.status === "Done" ? `h#${r.handle}` : r.status,
            status: r.status,
          })
        }
      }
      let jitNs = 0, ops = 0, misses = 0
      for (const args of inputs.workload) {
        const exp = expect(args)
        const m = session.wasmMeasureTree(prog, args, [], fuel, reps)
        if (!m || m.status !== "Done" || m.jitNs == null || !m.agree || !session.equal!(m.valueHandle, exp)) {
          rememberCegis(args)
          return errScore("L1-grid+v8+jit", "counterexample", `workload disagreed on ${inputs.describe(args)}`, {
            args: inputs.describe(args),
            expected: `h#${exp}`,
            got: m?.status ?? "null",
            status: m?.status ?? "Error",
          })
        }
        jitNs += m.jitNs
        ops += m.ops
        misses += m.misses
      }
      const n = inputs.workload.length
      return okScore(Math.max(1, jitNs / n), "L1-grid+v8+jit", {
        certKind: "bounded-exhaustive",
        jitNs: jitNs / n,
        ops: ops / n,
        misses: misses / n,
      })
    },
  }

  void archive
  return {
    name: def.name,
    arity: def.arity,
    isTree: def.category !== "first-order-u64",
    dispSource: def.dispSource,
    typeSig: def.typeSig,
    baselineScore,
    weight: Math.max(1, Math.round(def.selfSteps / 100) || 100),
    tower: [L0, L1],
  }
}

export { U64_MAX }
