// Real-world Application 2: Disp-Native Automatic Equality Proof Tactic (`:= auto`).
//
// Combines:
//   - Disp's real surface parser (`parseExpr` & `parseItems` from `src/parse.ts` — zero hand-rolled parser or regex)
//   - Kernel-checked algebraic library `lib/search/laws.disp` (clean 1-line `seq(...)` proofs, zero inline boilerplate)
//   - F0a-compiled pure-Disp `lib/search/tactic.disp` (`tac_congruence`) for fast ground congruence pre-checks
//   - E-graph + bidirectional AC BFS rewrite search + Bool splitting + automatic structural induction
//   - Live verification in Disp's `T_1` kernel under `strictKernel: true` + opt-in `parseProgram(..., { resolveAutoHole })`

import { existsSync, readFileSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import { parseExpr, parseItems, type Expr, type RecMember } from "../../../src/parse.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { treeBuilder } from "./ast.js"
import { autoCompileDispFiles } from "./auto-compile.js"
import {
  DISP_EQUIV_AND_LAW_RULES,
  DispEGraph,
  dispTermToSource,
  formatDispTerm,
  termEquals,
  type DispRewriteRule,
  type DispTerm,
  type Pat,
} from "./disp-egraph.js"
import { proveBitvecEquivWithSat, type BvExpr } from "./sat-cdcl.js"

// ---- 1. Kernel-Checked Disp Base Lemma Library (`lib/search/laws.disp`)

export const LAWS_MODULE_PATH = "lib/search/laws.disp"

export interface DispBaseLemma {
  name: string
  ruleName: string
  /// Ordered parameter names matching the pattern variables in `lhsPat`.
  paramNames: string[]
  lhsPat: Pat
  rhsPat: Pat
  /// When true, the tactic may apply `rhs -> lhs` as well as `lhs -> rhs` (e.g. AC/involutive laws).
  bidirectional?: boolean
  /// Checked `.disp` module exporting this theorem (defaults to `lib/search/laws.disp`).
  importedFrom: string
  /// Direct Disp call head (e.g. `len_map`, `add_comm`, or a module-discovered theorem name).
  callHead: string
}

const pv = (name: string): Pat => ({ kind: "pvar", name })
const pn = (op: string, ...args: Pat[]): Pat => ({ kind: "node", op, args })
const law = (
  name: string,
  paramNames: string[],
  lhsPat: Pat,
  rhsPat: Pat,
  bidirectional = false,
): DispBaseLemma => ({
  name,
  ruleName: name,
  paramNames,
  lhsPat,
  rhsPat,
  bidirectional,
  importedFrom: resolve(LAWS_MODULE_PATH),
  callHead: name,
})

/// Pattern index over the 15 kernel-checked `Eq` theorems in `lib/search/laws.disp`.
/// Every theorem is proved once in Disp (`lib/search/laws.disp`), so synthesized proofs are
/// clean 1-line `seq(...)` chains with zero pasted `let T_... / let rec pf_...` boilerplate.
export const KERNEL_BASE_LEMMAS: readonly DispBaseLemma[] = [
  law("append_nil_r", ["xs"], pn("append", pv("xs"), pn("nil")), pv("xs")),
  law("append_nil_l", ["xs"], pn("append", pn("nil"), pv("xs")), pv("xs")),
  law(
    "append_assoc",
    ["xs", "ys", "zs"],
    pn("append", pn("append", pv("xs"), pv("ys")), pv("zs")),
    pn("append", pv("xs"), pn("append", pv("ys"), pv("zs"))),
    true,
  ),
  law(
    "map_map_fuse",
    ["xs", "f", "g"],
    pn("map", pn("map", pv("xs"), pv("f")), pv("g")),
    pn("map", pv("xs"), pn("comp", pv("g"), pv("f"))),
  ),
  law("len_map", ["xs", "f"], pn("len", pn("map", pv("xs"), pv("f"))), pn("len", pv("xs"))),
  law("len_append", ["xs", "ys"], pn("len", pn("append", pv("xs"), pv("ys"))), pn("add", pn("len", pv("xs")), pn("len", pv("ys")))),
  law("add_zero_l", ["x"], pn("add", pn("zero"), pv("x")), pv("x")),
  law("add_zero_r", ["x"], pn("add", pv("x"), pn("zero")), pv("x")),
  law("add_succ_r", ["x", "y"], pn("add", pv("x"), pn("succ", pv("y"))), pn("succ", pn("add", pv("x"), pv("y"))), true),
  law(
    "add_assoc",
    ["x", "y", "z"],
    pn("add", pn("add", pv("x"), pv("y")), pv("z")),
    pn("add", pv("x"), pn("add", pv("y"), pv("z"))),
    true,
  ),
  law("add_comm", ["x", "y"], pn("add", pv("x"), pv("y")), pn("add", pv("y"), pv("x")), true),
  law("add_self_dbl", ["x"], pn("add", pv("x"), pv("x")), pn("dbl", pv("x")), true),
  law("mul_zero_r", ["x"], pn("mul", pv("x"), pn("zero")), pn("zero")),
  law("mul_one_r", ["x"], pn("mul", pv("x"), pn("succ", pn("zero"))), pv("x")),
  law("not_not", ["b"], pn("not", pn("not", pv("b"))), pv("b"), true),
]

// ---- 2. Concrete Term Matching & Rewrite Chain Synthesis (E-Graph + Bidirectional BFS)

function matchTermPat(pat: Pat, term: DispTerm, env: Map<string, DispTerm>): boolean {
  if (pat.kind === "pvar") {
    const prev = env.get(pat.name)
    if (prev) return termEquals(prev, term)
    env.set(pat.name, term)
    return true
  }
  if (pat.op !== term.op || pat.args.length !== term.args.length) return false
  for (let i = 0; i < pat.args.length; i++) {
    if (!matchTermPat(pat.args[i], term.args[i], env)) return false
  }
  return true
}

function substTermPat(pat: Pat, env: Map<string, DispTerm>): DispTerm {
  if (pat.kind === "pvar") return env.get(pat.name)!
  return { op: pat.op, args: pat.args.map(a => substTermPat(a, env)) }
}

export interface AppliedLemmaStep {
  lemma: DispBaseLemma
  bindings: Map<string, DispTerm>
  before: DispTerm
  after: DispTerm
  dispCutCall: string
}

function makeLemmaCutCall(lemma: DispBaseLemma, env: Map<string, DispTerm>): string {
  const callArgs = lemma.paramNames.map(p => dispTermToSource(env.get(p)!)).join(", ")
  return callArgs.length > 0 ? `${lemma.callHead}(${callArgs})` : lemma.callHead
}

function allOneStepRewrites(
  term: DispTerm,
  lemmas: readonly DispBaseLemma[],
  allowReverse = false,
): AppliedLemmaStep[] {
  const out: AppliedLemmaStep[] = []
  for (const lemma of lemmas) {
    const envF = new Map<string, DispTerm>()
    if (matchTermPat(lemma.lhsPat, term, envF)) {
      const after = substTermPat(lemma.rhsPat, envF)
      if (!termEquals(term, after)) {
        out.push({ lemma, bindings: envF, before: term, after, dispCutCall: makeLemmaCutCall(lemma, envF) })
      }
    }
    if (allowReverse && lemma.bidirectional) {
      const envR = new Map<string, DispTerm>()
      if (matchTermPat(lemma.rhsPat, term, envR) && lemma.paramNames.every(p => envR.has(p))) {
        const after = substTermPat(lemma.lhsPat, envR)
        if (!termEquals(term, after)) {
          out.push({ lemma, bindings: envR, before: term, after, dispCutCall: makeLemmaCutCall(lemma, envR) })
        }
      }
    }
  }
  for (let i = 0; i < term.args.length; i++) {
    const subs = allOneStepRewrites(term.args[i], lemmas, allowReverse)
    for (const sub of subs) {
      const nextArgs = term.args.map((a, idx) => (idx === i ? sub.after : a))
      out.push({ ...sub, before: term, after: { op: term.op, args: nextArgs } })
    }
  }
  return out
}

function rewriteOneStep(
  term: DispTerm,
  lemmas: readonly DispBaseLemma[],
): AppliedLemmaStep | null {
  for (const lemma of lemmas) {
    if (lemma.name === "add_comm") continue
    const env = new Map<string, DispTerm>()
    if (matchTermPat(lemma.lhsPat, term, env)) {
      const after = substTermPat(lemma.rhsPat, env)
      if (termEquals(term, after)) continue
      return { lemma, bindings: env, before: term, after, dispCutCall: makeLemmaCutCall(lemma, env) }
    }
  }
  for (let i = 0; i < term.args.length; i++) {
    const sub = rewriteOneStep(term.args[i], lemmas)
    if (sub) {
      const nextArgs = term.args.map((a, idx) => (idx === i ? sub.after : a))
      return { ...sub, before: term, after: { op: term.op, args: nextArgs } }
    }
  }
  return null
}

function normalizeWithLemmaSteps(
  term: DispTerm,
  lemmas: readonly DispBaseLemma[] = KERNEL_BASE_LEMMAS,
  maxSteps = 16,
): { nf: DispTerm; steps: AppliedLemmaStep[] } {
  let cur = term
  const steps: AppliedLemmaStep[] = []
  for (let i = 0; i < maxSteps; i++) {
    const st = rewriteOneStep(cur, lemmas)
    if (!st) break
    steps.push(st)
    cur = st.after
  }
  return { nf: cur, steps }
}

function searchBidirectionalLemmaChain(
  lhs: DispTerm,
  rhs: DispTerm,
  lemmas: readonly DispBaseLemma[],
  opts: { maxDepth?: number; maxStates?: number } = {},
): AppliedLemmaStep[] | null {
  const maxDepth = opts.maxDepth ?? 4
  const maxStates = opts.maxStates ?? 250
  const keyOf = (t: DispTerm): string => formatDispTerm(t)

  const kL = keyOf(lhs)
  const kR = keyOf(rhs)
  if (kL === kR) return []

  const seenL = new Map<string, AppliedLemmaStep[]>([[kL, []]])
  const seenR = new Map<string, AppliedLemmaStep[]>([[kR, []]])
  let frontierL: DispTerm[] = [lhs]
  let frontierR: DispTerm[] = [rhs]

  for (let depth = 0; depth < maxDepth; depth++) {
    const nextL: DispTerm[] = []
    for (const t of frontierL) {
      const path = seenL.get(keyOf(t))!
      for (const st of allOneStepRewrites(t, lemmas, true)) {
        const k = keyOf(st.after)
        if (seenL.has(k)) continue
        const nextPath = [...path, st]
        if (seenR.has(k)) return [...nextPath, ...seenR.get(k)!.slice().reverse()]
        if (seenL.size < maxStates) {
          seenL.set(k, nextPath)
          nextL.push(st.after)
        }
      }
    }
    frontierL = nextL

    const nextR: DispTerm[] = []
    for (const t of frontierR) {
      const path = seenR.get(keyOf(t))!
      for (const st of allOneStepRewrites(t, lemmas, true)) {
        const k = keyOf(st.after)
        if (seenR.has(k)) continue
        const nextPath = [...path, st]
        if (seenL.has(k)) return [...seenL.get(k)!, ...nextPath.slice().reverse()]
        if (seenR.size < maxStates) {
          seenR.set(k, nextPath)
          nextR.push(st.after)
        }
      }
    }
    frontierR = nextR
    if (frontierL.length === 0 && frontierR.length === 0) break
  }
  return null
}

// ---- 2b. Real Disp AST (`src/parse.ts`) -> `DispTerm` / `ProofGoal` / Module Lemma Discovery

const SURFACE_OP_CANON: Record<string, string> = {
  "Nat.add": "add",
  "Nat.mul": "mul",
  "Nat.dbl": "dbl",
  "Nat.saturating_sub": "sub",
  "List.map": "map",
  "List.filter": "filter",
  "List.reverse": "rev",
  "List.append": "append",
  "List.length": "len",
  reverse: "rev",
  length: "len",
}

const KNOWN_TYPE_CONSTRUCTORS = new Set(["Nat", "List", "Bool", "Tree", "Option", "Pair", "U64"])

function uncurrySurfaceApp(e: Expr): { head: Expr; args: Expr[] } {
  const args: Expr[] = []
  let cur = e
  while (cur.tag === "app") {
    args.push(cur.x)
    cur = cur.f
  }
  args.reverse()
  return { head: cur, args }
}

function dottedName(e: Expr): string | null {
  if (e.tag === "var") return e.name
  if (e.tag === "proj") {
    const base = dottedName(e.target)
    return base ? `${base}.${e.field}` : null
  }
  return null
}

function exprToTypeString(e: Expr): string {
  switch (e.tag) {
    case "var": return e.name
    case "leaf": return "t"
    case "proj": return `${exprToTypeString(e.target)}.${e.field}`
    case "app": {
      const { head, args } = uncurrySurfaceApp(e)
      return `${exprToTypeString(head)}(${args.map(exprToTypeString).join(", ")})`
    }
    case "binder": {
      if (e.params.length === 1 && e.params[0].name === null && e.params[0].type) {
        return `${exprToTypeString(e.params[0].type)} -> ${exprToTypeString(e.body)}`
      }
      const ps = e.params.map(p => (p.name && p.type ? `${p.name} : ${exprToTypeString(p.type)}` : p.name ?? "_")).join(", ")
      return `{${ps}} -> ${exprToTypeString(e.body)}`
    }
    default:
      throw new Error(`exprToTypeString: unsupported type AST '${e.tag}'`)
  }
}

/// Convert a real Disp surface AST (`Expr` from `src/parse.ts`) into a `DispTerm` for e-graph / tactic search.
export function exprToDispTerm(expr: Expr, boundVars: ReadonlySet<string> = new Set()): DispTerm {
  switch (expr.tag) {
    case "leaf":
      return { op: "nil", args: [] }
    case "num": {
      let n = expr.value
      let cur: DispTerm = { op: "zero", args: [] }
      while (n-- > 0) cur = { op: "succ", args: [cur] }
      return cur
    }
    case "var": {
      if (expr.name === "zero") return { op: "zero", args: [] }
      if (expr.name === "nil") return { op: "nil", args: [] }
      if (expr.name === "true") return { op: "true", args: [] }
      if (expr.name === "false") return { op: "false", args: [] }
      return { op: `var:${expr.name}`, args: [] }
    }
    case "binder": {
      // Composition lambda `{x} => g(f(x))` -> `comp(g, f)`
      if (expr.fat && expr.params.length === 1 && expr.params[0].name) {
        const param = expr.params[0].name
        const nextBound = new Set(boundVars); nextBound.add(param)
        const body = exprToDispTerm(expr.body, nextBound)
        if (
          body.args.length === 1 &&
          body.args[0].args.length === 1 &&
          body.args[0].args[0].op === `var:${param}`
        ) {
          return {
            op: "comp",
            args: [{ op: `var:${body.op}`, args: [] }, { op: `var:${body.args[0].op}`, args: [] }],
          }
        }
      }
      throw new Error("exprToDispTerm: unsupported lambda form")
    }
    case "proj": {
      // Zero-arg postfix method like `xs.length` or `xs.reverse`
      const dn = dottedName(expr)
      if (dn && SURFACE_OP_CANON[dn]) return { op: SURFACE_OP_CANON[dn], args: [] }
      if (expr.target.tag === "var" && KNOWN_TYPE_CONSTRUCTORS.has(expr.target.name)) {
        return { op: SURFACE_OP_CANON[`${expr.target.name}.${expr.field}`] ?? `${expr.target.name}.${expr.field}`, args: [] }
      }
      const op = SURFACE_OP_CANON[expr.field] ?? expr.field
      return { op, args: [exprToDispTerm(expr.target, boundVars)] }
    }
    case "app": {
      const { head, args } = uncurrySurfaceApp(expr)
      // Method-call syntax `xs.append(ys)` / `xs.map(f)` -> `append(xs, ys)` / `map(xs, f)`
      if (
        head.tag === "proj" &&
        !(head.target.tag === "var" && KNOWN_TYPE_CONSTRUCTORS.has(head.target.name))
      ) {
        const op = SURFACE_OP_CANON[head.field] ?? head.field
        return {
          op,
          args: [exprToDispTerm(head.target, boundVars), ...args.map(a => exprToDispTerm(a, boundVars))],
        }
      }
      const rawName = dottedName(head)
      if (!rawName) throw new Error(`exprToDispTerm: unsupported call head '${head.tag}'`)
      const op = SURFACE_OP_CANON[rawName] ?? rawName
      return { op, args: args.map(a => exprToDispTerm(a, boundVars)) }
    }
    default:
      throw new Error(`exprToDispTerm: unsupported expression AST '${expr.tag}'`)
  }
}

/// Parse a Disp surface expression using Disp's real parser (`src/parse.ts`) into a `DispTerm`.
export function parseDispTerm(src: string, boundVars: ReadonlySet<string> = new Set()): DispTerm {
  return exprToDispTerm(parseExpr(src), boundVars)
}

/// Extract a `ProofGoal` directly from a parsed Disp Pi/Eq type AST (`Expr` from `src/parse.ts`).
export function exprToProofGoal(typeExpr: Expr, name = "goal"): ProofGoal {
  const binders: ProofBinder[] = []
  let cur: Expr = typeExpr
  while (cur.tag === "binder" && !cur.fat) {
    for (const p of cur.params) {
      if (!p.name || !p.type) {
        throw new Error(`exprToProofGoal: expected named typed binder '{name : Type}' in '${name}'`)
      }
      binders.push({ name: p.name, type: exprToTypeString(p.type) })
    }
    cur = cur.body
  }
  const { head, args } = uncurrySurfaceApp(cur)
  if (head.tag !== "var" || head.name !== "Eq" || args.length !== 2) {
    throw new Error(`exprToProofGoal: expected 'Eq(lhs, rhs)' return type in '${name}'`)
  }
  const boundSet = new Set(binders.map(b => b.name))
  return {
    name,
    binders,
    lhs: exprToDispTerm(args[0], boundSet),
    rhs: exprToDispTerm(args[1], boundSet),
  }
}

/// Parse a Disp equality theorem signature using Disp's real parser (`src/parse.ts`):
///   `{xs : List(Tree), f : Tree -> Tree} -> Eq(length(map(xs, f)), length(xs))`
/// or curried `{x : Nat} -> {y : Nat} -> Eq(Nat.add(x, y), Nat.add(y, x))`.
export function parseDispEqGoal(sigSrc: string, name = "goal"): ProofGoal {
  return exprToProofGoal(parseExpr(sigSrc), name)
}

function termToPat(t: DispTerm, paramSet: ReadonlySet<string>): Pat {
  if (t.args.length === 0 && t.op.startsWith("var:")) {
    const v = t.op.slice(4)
    if (paramSet.has(v)) return { kind: "pvar", name: v }
  }
  return { kind: "node", op: t.op, args: t.args.map(a => termToPat(a, paramSet)) }
}

function isHoleExpr(e: Expr | null): boolean {
  if (!e) return true
  if (e.tag === "var" && (e.name === "auto" || e.name === "todo")) return true
  if (e.tag === "app" && e.f.tag === "var" && e.f.name === "todo") return true
  return false
}

/// Parse `.disp` source files via Disp's real parser (`parseItems` from `src/parse.ts`),
/// following `open use` / `use` imports and auto-discovering already-proved `Eq(lhs, rhs)`
/// theorems as reusable `DispBaseLemma` rules (zero regex scraping!).
export function discoverModuleEqLemmas(filePaths: readonly string[]): DispBaseLemma[] {
  const visited = new Set<string>()
  const out: DispBaseLemma[] = []
  const seenNames = new Set<string>()
  const lawsAbs = resolve(LAWS_MODULE_PATH)

  const scanFile = (filePath: string) => {
    const abs = resolve(filePath)
    if (visited.has(abs) || !existsSync(abs)) return
    visited.add(abs)
    const src = readFileSync(abs, "utf-8")
    let items: RecMember[]
    try {
      items = parseItems(src, abs)
    } catch {
      return
    }

    for (const item of items) {
      if (item.tag === "open" && item.expr.tag === "use") {
        const dep = resolve(dirname(abs), item.expr.path)
        if (dep !== lawsAbs && existsSync(dep)) scanFile(dep)
        continue
      }
      if (item.tag === "field" && item.value?.tag === "use") {
        const dep = resolve(dirname(abs), item.value.path)
        if (dep !== lawsAbs && existsSync(dep)) scanFile(dep)
        continue
      }
      if (item.tag !== "field" || !item.type || isHoleExpr(item.value)) continue
      if (abs === lawsAbs) continue
      if (seenNames.has(item.name)) continue
      try {
        const goal = exprToProofGoal(item.type, item.name)
        const paramNames = goal.binders.map(b => b.name)
        const paramSet = new Set(paramNames)
        const lhsPat = termToPat(goal.lhs, paramSet)
        const rhsPat = termToPat(goal.rhs, paramSet)
        if (lhsPat.kind === "pvar") continue
        seenNames.add(item.name)
        out.push({
          name: `mod_${item.name}`,
          ruleName: `mod_${item.name}`,
          paramNames,
          lhsPat,
          rhsPat,
          bidirectional: rhsPat.kind !== "pvar",
          importedFrom: abs,
          callHead: item.name,
        })
      } catch {
        // Ignore complex dependent signatures outside first-order Eq patterns
      }
    }
  }

  for (const fp of filePaths) scanFile(fp)
  return out
}

// ---- 2c. Fast JIT-Compiled Pure-Disp `tac_congruence` Ground Pre-Check (`lib/search/tactic.disp`)

interface CompiledDispCongruence {
  session: WasmEvalSession
  progHandle: number
}

function encodeDispTermForTactic(s: WasmEvalSession, t: DispTerm): number {
  const tb = treeBuilder(s)
  return tb.pair(tb.str(t.op), tb.list(t.args.map(a => encodeDispTermForTactic(s, a))))
}

/// Check ground equality `lhs == rhs` modulo `hyps` directly using F0a-compiled
/// `lib/search/tactic.disp`'s `tac_congruence`.
export function checkGroundCongruenceWithDispTactic(
  compiled: CompiledDispCongruence,
  hyps: readonly [DispTerm, DispTerm][],
  lhs: DispTerm,
  rhs: DispTerm,
): boolean {
  const s = compiled.session
  const tb = treeBuilder(s)
  const hypsH = tb.list(
    hyps.map(([a, b]) => tb.pair(encodeDispTermForTactic(s, a), encodeDispTermForTactic(s, b))),
  )
  const m = s.wasmMeasureTree(
    compiled.progHandle,
    [hypsH, encodeDispTermForTactic(s, lhs), encodeDispTermForTactic(s, rhs)],
    [],
    200_000,
    1,
  )
  return m !== null && m.status === "Done" && m.valueHandle === s.leaf()
}

// ---- 3. Automatic Equality Proof Tactic (`autoProveDispEq`)

export interface ProofBinder {
  name: string
  type: "Nat" | "Bool" | "List(Tree)" | "Tree" | "Tree -> Tree" | "Tree -> Bool" | string
}

export interface ProofGoal {
  name: string
  binders: readonly ProofBinder[]
  lhs: DispTerm
  rhs: DispTerm
}

export interface AutoProofResult {
  name: string
  proved: boolean
  strategy: "direct" | "case-split" | "auto-induction" | "egraph-chain" | "bfs-chain" | "refuted-sat" | "failed"
  lemmasUsed: string[]
  steps: { before: string; after: string; lemma: string; cut: string }[]
  synthesizedDispProof: string
  usesLawsModule: boolean
  kernelVerified: boolean
  ms: number
}

function renderProofChain(cuts: readonly string[], mode: "t1" | "t0"): string {
  if (cuts.length === 0) return "t"
  if (mode === "t0") {
    return cuts.reduceRight((acc, cut) => `if (is_leaf(${cut})) { ${acc} } else { t }`, "t")
  }
  return cuts.reduceRight((acc, cut) => `seq(${cut}, ${acc})`, "t")
}

function checkSynthesizedProofInKernel(
  session: WasmEvalSession,
  binders: readonly ProofBinder[],
  lhs: DispTerm,
  rhs: DispTerm,
  proofTerm: string,
  fuel = 300000,
  extraImports: readonly string[] = [],
  includeLaws = false,
): boolean {
  const piPrefix = binders.map(b => `{${b.name} : ${b.type}} -> `).join("")
  const importSet = new Set<string>(extraImports.map(p => resolve(p)))
  if (includeLaws) importSet.add(resolve(LAWS_MODULE_PATH))
  const importLines = [...importSet].map(p => `open use "${p}"`)
  const src = [
    `open use "lib/kernel/prelude.disp"`,
    `open use "lib/nat.disp"`,
    `open use "lib/list.disp"`,
    ...importLines,
    `let _v := why_at(6, ${fuel}, ${piPrefix}Eq(${dispTermToSource(lhs)}, ${dispTermToSource(rhs)}), ${proofTerm})`,
    `_ok := _v == YES`,
  ].join("\n") + "\n"

  const decls = parseProgram(src, resolve("_tactic_verify.disp"), {
    session: session as unknown as Session<Tree>,
  })
  const okDef = decls.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_ok")
  return okDef !== undefined && (okDef.tree as unknown as number) === session.leaf()
}

/// Reusable warm tactic verifier: pre-loads `lib/search/laws.disp` once in `strictKernel: true`
/// AND pre-compiles `lib/search/tactic.disp` (`tac_congruence`) via F0a for instant ground checks.
export interface CachedTacticRunner {
  readonly session: WasmEvalSession
  prove: (goal: ProofGoal, opts?: AutoProveOpts) => AutoProofResult
  checkGroundCongruence: (hyps: readonly [DispTerm, DispTerm][], lhs: DispTerm, rhs: DispTerm) => boolean
}

export function createCachedTacticRunner(session: WasmEvalSession): CachedTacticRunner {
  // Warm up checked `lib/search/laws.disp` once in this session's arena/memo table
  const warmSrc = [
    `open use "lib/kernel/prelude.disp"`,
    `open use "lib/nat.disp"`,
    `open use "lib/list.disp"`,
    `open use "${resolve(LAWS_MODULE_PATH)}"`,
    `_warm := true`,
  ].join("\n") + "\n"
  parseProgram(warmSrc, resolve("_tactic_warm.disp"), { session: session as unknown as Session<Tree> })

  // Pre-compile pure-Disp `lib/search/tactic.disp` (`tac_congruence`) via F0a
  let tacCompiled: CompiledDispCongruence | null = null
  try {
    const { compiled } = autoCompileDispFiles(session, ["lib/search/tactic.disp"], {
      raw: true,
      filterNames: new Set(["tac_congruence"]),
    })
    const tc = compiled.find(c => c.name === "tac_congruence")
    if (tc) tacCompiled = { session, progHandle: tc.progHandle }
  } catch {
    tacCompiled = null
  }

  return {
    session,
    prove: (goal, opts) => autoProveDispEq(session, goal, { ...opts, _tacCompiled: tacCompiled }),
    checkGroundCongruence: (hyps, lhs, rhs) =>
      tacCompiled ? checkGroundCongruenceWithDispTactic(tacCompiled, hyps, lhs, rhs) : termEquals(lhs, rhs),
  }
}

export interface AutoProveOpts {
  rules?: readonly DispRewriteRule[]
  extraLemmas?: readonly DispBaseLemma[]
  extraImports?: readonly string[]
  mode?: "t1" | "t0"
  fuel?: number
  /** @internal */
  _tacCompiled?: CompiledDispCongruence | null
}

/// Automatically prove a Disp equational theorem `Eq(lhs, rhs)` and verify the synthesized 1-line
/// proof term LIVE in Disp's kernel under `strictKernel: true`.
export function autoProveDispEq(
  session: WasmEvalSession,
  goal: ProofGoal,
  opts: AutoProveOpts = {},
): AutoProofResult {
  const t0 = performance.now()
  const argNames = goal.binders.map(b => b.name)
  const fuel = opts.fuel ?? 300000
  const mode = opts.mode ?? "t1"
  const lemmas: DispBaseLemma[] = [...(opts.extraLemmas ?? []), ...KERNEL_BASE_LEMMAS]
  const lawsAbs = resolve(LAWS_MODULE_PATH)

  // Step 0: Fast JIT-compiled pure-Disp `tac_congruence` ground pre-check (zero-hypothesis reflexivity)
  if (opts._tacCompiled && checkGroundCongruenceWithDispTactic(opts._tacCompiled, [], goal.lhs, goal.rhs)) {
    const directPf = `{${argNames.map(n => `_${n}`).join(", ")}} => t`
    if (checkSynthesizedProofInKernel(session, goal.binders, goal.lhs, goal.rhs, directPf, fuel, opts.extraImports)) {
      return {
        name: goal.name,
        proved: true,
        strategy: "direct",
        lemmasUsed: [],
        steps: [],
        synthesizedDispProof: directPf,
        usesLawsModule: false,
        kernelVerified: true,
        ms: performance.now() - t0,
      }
    }
  }

  const tryVerifySteps = (
    allSteps: readonly AppliedLemmaStep[],
    strategy: "egraph-chain" | "bfs-chain",
  ): AutoProofResult | null => {
    const usedLemmas = new Map<string, DispBaseLemma>()
    const imports = new Set<string>(opts.extraImports ?? [])
    let usesLawsModule = false
    for (const st of allSteps) {
      usedLemmas.set(st.lemma.name, st.lemma)
      if (resolve(st.lemma.importedFrom) === lawsAbs) usesLawsModule = true
      imports.add(st.lemma.importedFrom)
    }
    const chain = renderProofChain(allSteps.map(s => s.dispCutCall), mode)
    const proofTerm = `{${argNames.join(", ")}} => ${chain}`
    const ok = checkSynthesizedProofInKernel(
      session,
      goal.binders,
      goal.lhs,
      goal.rhs,
      proofTerm,
      fuel,
      [...imports],
      usesLawsModule,
    )
    if (!ok) return null
    return {
      name: goal.name,
      proved: true,
      strategy,
      lemmasUsed: [...usedLemmas.keys()],
      steps: allSteps.map(s => ({
        before: formatDispTerm(s.before),
        after: formatDispTerm(s.after),
        lemma: s.lemma.name,
        cut: s.dispCutCall,
      })),
      synthesizedDispProof: proofTerm,
      usesLawsModule,
      kernelVerified: true,
      ms: performance.now() - t0,
    }
  }

  // Step 1: E-graph equivalence decision + oriented lemma-chain synthesis
  const eg = new DispEGraph()
  const lId = eg.addTerm(goal.lhs)
  const rId = eg.addTerm(goal.rhs)
  const algRules = (opts.rules ?? DISP_EQUIV_AND_LAW_RULES).filter(
    r => r.category === "algebraic" || r.category === "deforestation",
  )
  const extraRules: DispRewriteRule[] = (opts.extraLemmas ?? []).map(l => ({
    name: l.ruleName,
    lemma: l.name,
    category: "algebraic",
    lhs: l.lhsPat,
    rhs: l.rhsPat,
    bidirectional: l.bidirectional,
  }))
  eg.saturate([...algRules, ...extraRules], { iterLimit: 10, nodeLimit: 1000 })
  const egConnected = eg.find(lId) === eg.find(rId)

  if (egConnected) {
    const normL = normalizeWithLemmaSteps(goal.lhs, lemmas)
    const normR = normalizeWithLemmaSteps(goal.rhs, lemmas)
    const allSteps = [...normL.steps, ...normR.steps]
    if (termEquals(normL.nf, normR.nf) && allSteps.length > 0) {
      const hit = tryVerifySteps(allSteps, "egraph-chain")
      if (hit) return hit
    }
  }

  // Step 2: Bidirectional / AC meet-in-the-middle BFS lemma search
  const bfsSteps = searchBidirectionalLemmaChain(goal.lhs, goal.rhs, lemmas, { maxDepth: 4, maxStates: 250 })
  if (bfsSteps && bfsSteps.length > 0) {
    const hit = tryVerifySteps(bfsSteps, "bfs-chain")
    if (hit) return hit
  }

  // Step 3: Direct reflexivity (`{_...} => t`)
  const directPf = `{${argNames.map(n => `_${n}`).join(", ")}} => t`
  if (checkSynthesizedProofInKernel(session, goal.binders, goal.lhs, goal.rhs, directPf, fuel, opts.extraImports)) {
    return {
      name: goal.name,
      proved: true,
      strategy: "direct",
      lemmasUsed: [],
      steps: [],
      synthesizedDispProof: directPf,
      usesLawsModule: false,
      kernelVerified: true,
      ms: performance.now() - t0,
    }
  }

  // Step 4: Bool case splitting (`if (b) { t } else { t }`)
  for (const b of goal.binders) {
    if (b.type !== "Bool") continue
    const splitPf = `{${argNames.join(", ")}} => if (${b.name}) { t } else { t }`
    if (checkSynthesizedProofInKernel(session, goal.binders, goal.lhs, goal.rhs, splitPf, fuel, opts.extraImports)) {
      return {
        name: goal.name,
        proved: true,
        strategy: "case-split",
        lemmasUsed: [`split(${b.name}:Bool)`],
        steps: [],
        synthesizedDispProof: splitPf,
        usesLawsModule: false,
        kernelVerified: true,
        ms: performance.now() - t0,
      }
    }
  }

  // Step 5: Automatic single-variable structural induction on each `Nat` or `List(Tree)` binder
  for (const b of goal.binders) {
    if (b.type !== "Nat" && b.type !== "List(Tree)") continue
    const recArgs = argNames
      .map(n => (n === b.name ? (b.type === "Nat" ? `nat_pred(${n})` : `${n}.tail`) : n))
      .join(", ")
    const baseTest = b.type === "Nat" ? `is_zero(${b.name})` : `${b.name}.is_nil`
    const indPf = `fix({__pf, ${argNames.join(", ")}} => if (${baseTest}) { t } else { __pf(${recArgs}) })`
    if (checkSynthesizedProofInKernel(session, goal.binders, goal.lhs, goal.rhs, indPf, fuel, opts.extraImports)) {
      return {
        name: goal.name,
        proved: true,
        strategy: "auto-induction",
        lemmasUsed: [`ind(${b.name}:${b.type})`],
        steps: [],
        synthesizedDispProof: indPf,
        usesLawsModule: false,
        kernelVerified: true,
        ms: performance.now() - t0,
      }
    }
  }

  return {
    name: goal.name,
    proved: false,
    strategy: "failed",
    lemmasUsed: [],
    steps: [],
    synthesizedDispProof: "",
    usesLawsModule: false,
    kernelVerified: false,
    ms: performance.now() - t0,
  }
}

/// Build an opt-in `resolveAutoHole` callback for `parseProgram(..., { resolveAutoHole })`.
/// Whenever a checked Disp module declares `name : { ... } -> Eq(lhs, rhs) := auto`, synthesizes
/// a clean 1-line proof `Expr` referencing `lib/search/laws.disp` (and discovered module lemmas)
/// and returns it to Disp's elaborator so Disp's own `T_1` kernel verifies it with zero trust.
export function createAutoHoleResolver(
  runner: CachedTacticRunner,
  opts: AutoProveOpts = {},
): (info: { name: string; typeExpr: Expr; sourcePath?: string }) => Expr | null {
  return ({ name, typeExpr, sourcePath }) => {
    try {
      const goal = exprToProofGoal(typeExpr, name)
      const discovered = sourcePath && existsSync(sourcePath) ? discoverModuleEqLemmas([sourcePath]) : []
      const res = runner.prove(goal, {
        ...opts,
        extraLemmas: [...(opts.extraLemmas ?? []), ...discovered],
      })
      if (!res.proved || !res.synthesizedDispProof) return null
      return parseExpr(res.synthesizedDispProof)
    } catch {
      return null
    }
  }
}

/// Fast SAT/bitvector pre-check for U64/word conjectures: returns instant UNSAT proof or exact
/// concrete counterexample in <2 ms before invoking the Disp kernel.
export function precheckBitvecGoal(lhs: BvExpr, rhs: BvExpr, width = 8): {
  status: "proved-bv" | "refuted-sat"
  counterexample?: Record<string, bigint>
  ms: number
} {
  const t0 = performance.now()
  const r = proveBitvecEquivWithSat(lhs, rhs, { width })
  return {
    status: r.proved ? "proved-bv" : "refuted-sat",
    counterexample: r.counterexample,
    ms: performance.now() - t0,
  }
}
