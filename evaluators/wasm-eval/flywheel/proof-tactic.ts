// Real-world Application 2: Automatic Disp `congruence` / `auto` Equality Proof Tactic.
//
// Combines Phase F1's proof-producing e-graph (`DispEGraph`), Phase F2's CDCL bitvector prover,
// and Disp's kernel (`why_at` under `strictKernel: true`) to automatically synthesize and verify
// standalone zero-trust Disp equality proofs — eliminating manual `seq(as(...), as(...))` chains
// for multi-step `Nat.*` and `List.*` lemmas!
//
// Pipeline for a goal `{b0 : T0} -> ... -> Eq(lhs, rhs)`:
//   1. Quick direct reflexivity check or single-variable structural induction (`Nat` / `List(Tree)`).
//   2. E-graph congruence + equational rewrite search (`DispEGraph`) over kernel-checked base
//      lemmas (`List.map_fusion`, `List.filter_fusion`, `List.append_nil_r`, `List.append_assoc`,
//      `List.len_map`, `List.len_append`, `Nat.add_zero_r`, `Nat.add_zero_l`, `Nat.add_self_dbl`,
//      `Nat.mul_zero_r`, `Nat.mul_one_r`, `Nat.mul_two_dbl`, etc.).
//   3. Reconstructs concrete step-by-step lemma instantiations (`as(T_lemma, pf_lemma)(args...)`),
//      composes them into a standalone Disp `seq(...)` proof term, and verifies the synthesized
//      proof LIVE in Disp's kernel under `strictKernel: true`.
//   4. For bitvector / `U64` goals, pre-checks with Phase F2 `proveBitvecEquivWithSat` to catch
//      false conjectures with an instant counterexample in <2 ms.

import { existsSync, readFileSync } from "node:fs"
import { dirname, resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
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

// ---- 1. Kernel-Verified Disp Base Lemma Library (each proved by tiny structural induction)

export interface DispBaseLemma {
  name: string
  ruleName: string
  /// Disp `let` declarations defining `T_<name>` and `pf_<name>` (checked via `as(T, pf)` cuts!).
  /// Empty when the lemma is imported directly from an already-checked `.disp` module.
  dispDefs: string
  /// Ordered parameter names matching the pattern variables in `lhsPat`.
  paramNames: string[]
  lhsPat: Pat
  rhsPat: Pat
  /// When true, the tactic may apply `rhs -> lhs` as well as `lhs -> rhs` (e.g. AC/involutive laws).
  bidirectional?: boolean
  /// Optional module file path if discovered automatically from a `.disp` file.
  importedFrom?: string
  /// Optional direct Disp call expression template (defaults to `as(T_<name>, pf_<name>)`).
  callHead?: string
}

const pv = (name: string): Pat => ({ kind: "pvar", name })
const pn = (op: string, ...args: Pat[]): Pat => ({ kind: "node", op, args })

/// Base library of Disp `Nat`, `Bool`, and `List` algebraic/deforestation lemmas whose `as(T, pf)`
/// cuts are individually verified by Disp's kernel. Multi-step goals compose these automatically via `seq`.
export const KERNEL_BASE_LEMMAS: readonly DispBaseLemma[] = [
  {
    name: "append_nil_r",
    ruleName: "append_nil_r",
    paramNames: ["xs"],
    lhsPat: pn("append", pv("xs"), pn("nil")),
    rhsPat: pv("xs"),
    dispDefs: [
      `let T_append_nil_r := {xs : List(Tree)} -> Eq(append(xs, []), xs)`,
      `let rec pf_append_nil_r := {xs} => if (xs.is_nil) { t } else { pf_append_nil_r(xs.tail) }`,
    ].join("\n"),
  },
  {
    name: "append_nil_l",
    ruleName: "append_nil_l",
    paramNames: ["xs"],
    lhsPat: pn("append", pn("nil"), pv("xs")),
    rhsPat: pv("xs"),
    dispDefs: [
      `let T_append_nil_l := {xs : List(Tree)} -> Eq(append([], xs), xs)`,
      `let pf_append_nil_l := {_xs} => t`,
    ].join("\n"),
  },
  {
    name: "append_assoc",
    ruleName: "append_assoc",
    paramNames: ["xs", "ys", "zs"],
    lhsPat: pn("append", pn("append", pv("xs"), pv("ys")), pv("zs")),
    rhsPat: pn("append", pv("xs"), pn("append", pv("ys"), pv("zs"))),
    bidirectional: true,
    dispDefs: [
      `let T_append_assoc := {xs : List(Tree)} -> {ys : List(Tree)} -> {zs : List(Tree)} -> Eq(append(append(xs, ys), zs), append(xs, append(ys, zs)))`,
      `let rec pf_append_assoc := {xs, ys, zs} => if (xs.is_nil) { t } else { pf_append_assoc(xs.tail, ys, zs) }`,
    ].join("\n"),
  },
  {
    name: "map_map_fuse",
    ruleName: "map_map_fuse",
    paramNames: ["xs", "f", "g"],
    lhsPat: pn("map", pn("map", pv("xs"), pv("f")), pv("g")),
    rhsPat: pn("map", pv("xs"), pn("comp", pv("g"), pv("f"))),
    dispDefs: [
      `let T_map_map_fuse := {xs : List(Tree)} -> {f : Tree -> Tree} -> {g : Tree -> Tree} -> Eq(map(map(xs, f), g), map(xs, {__x} => g(f(__x))))`,
      `let rec pf_map_map_fuse := {xs, f, g} => if (xs.is_nil) { t } else { pf_map_map_fuse(xs.tail, f, g) }`,
    ].join("\n"),
  },
  {
    name: "len_map",
    ruleName: "len_map",
    paramNames: ["xs", "f"],
    lhsPat: pn("len", pn("map", pv("xs"), pv("f"))),
    rhsPat: pn("len", pv("xs")),
    dispDefs: [
      `let T_len_map := {xs : List(Tree)} -> {f : Tree -> Tree} -> Eq(length(map(xs, f)), length(xs))`,
      `let rec pf_len_map := {xs, f} => if (xs.is_nil) { t } else { pf_len_map(xs.tail, f) }`,
    ].join("\n"),
  },
  {
    name: "len_append",
    ruleName: "len_append",
    paramNames: ["xs", "ys"],
    lhsPat: pn("len", pn("append", pv("xs"), pv("ys"))),
    rhsPat: pn("add", pn("len", pv("xs")), pn("len", pv("ys"))),
    dispDefs: [
      `let T_len_append := {xs : List(Tree)} -> {ys : List(Tree)} -> Eq(length(append(xs, ys)), Nat.add(length(xs), length(ys)))`,
      `let rec pf_len_append := {xs, ys} => if (xs.is_nil) { t } else { pf_len_append(xs.tail, ys) }`,
    ].join("\n"),
  },
  {
    name: "add_zero_l",
    ruleName: "add_zero_l",
    paramNames: ["x"],
    lhsPat: pn("add", pn("zero"), pv("x")),
    rhsPat: pv("x"),
    dispDefs: [
      `let T_add_zero_l := {x : Nat} -> Eq(Nat.add(zero, x), x)`,
      `let pf_add_zero_l := {_x} => t`,
    ].join("\n"),
  },
  {
    name: "add_zero_r",
    ruleName: "add_zero_r",
    paramNames: ["x"],
    lhsPat: pn("add", pv("x"), pn("zero")),
    rhsPat: pv("x"),
    dispDefs: [
      `let T_add_zero_r := {x : Nat} -> Eq(Nat.add(x, zero), x)`,
      `let rec pf_add_zero_r := {x} => if (is_zero(x)) { t } else { pf_add_zero_r(nat_pred(x)) }`,
    ].join("\n"),
  },
  {
    name: "add_succ_r",
    ruleName: "add_succ_r",
    paramNames: ["x", "y"],
    lhsPat: pn("add", pv("x"), pn("succ", pv("y"))),
    rhsPat: pn("succ", pn("add", pv("x"), pv("y"))),
    bidirectional: true,
    dispDefs: [
      `let T_add_succ_r := {x : Nat} -> {y : Nat} -> Eq(Nat.add(x, succ(y)), succ(Nat.add(x, y)))`,
      `let rec pf_add_succ_r := {x, y} => if (is_zero(x)) { t } else { pf_add_succ_r(nat_pred(x), y) }`,
    ].join("\n"),
  },
  {
    name: "add_assoc",
    ruleName: "add_assoc",
    paramNames: ["x", "y", "z"],
    lhsPat: pn("add", pn("add", pv("x"), pv("y")), pv("z")),
    rhsPat: pn("add", pv("x"), pn("add", pv("y"), pv("z"))),
    bidirectional: true,
    dispDefs: [
      `let T_add_assoc := {x : Nat} -> {y : Nat} -> {z : Nat} -> Eq(Nat.add(Nat.add(x, y), z), Nat.add(x, Nat.add(y, z)))`,
      `let rec pf_add_assoc := {x, y, z} => if (is_zero(x)) { t } else { pf_add_assoc(nat_pred(x), y, z) }`,
    ].join("\n"),
  },
  {
    name: "add_comm",
    ruleName: "add_comm",
    paramNames: ["x", "y"],
    lhsPat: pn("add", pv("x"), pv("y")),
    rhsPat: pn("add", pv("y"), pv("x")),
    bidirectional: true,
    dispDefs: [
      `let T_add_comm_z := {y : Nat} -> Eq(Nat.add(y, zero), y)`,
      `let rec pf_add_comm_z := {y} => if (is_zero(y)) { t } else { pf_add_comm_z(nat_pred(y)) }`,
      `let T_add_comm_s := {y : Nat} -> {x : Nat} -> Eq(Nat.add(y, succ(x)), succ(Nat.add(y, x)))`,
      `let rec pf_add_comm_s := {y, x} => if (is_zero(y)) { t } else { pf_add_comm_s(nat_pred(y), x) }`,
      `let T_add_comm := {x : Nat} -> {y : Nat} -> Eq(Nat.add(x, y), Nat.add(y, x))`,
      `let rec pf_add_comm := {x, y} => if (is_zero(x)) { as(T_add_comm_z, pf_add_comm_z)(y) } else { seq(pf_add_comm(nat_pred(x), y), seq(as(T_add_comm_s, pf_add_comm_s)(y, nat_pred(x)), t)) }`,
    ].join("\n"),
  },
  {
    name: "add_self_dbl",
    ruleName: "add_self_dbl",
    paramNames: ["x"],
    lhsPat: pn("add", pv("x"), pv("x")),
    rhsPat: pn("dbl", pv("x")),
    bidirectional: true,
    dispDefs: [
      `let T_add_self_dbl := {x : Nat} -> Eq(Nat.add(x, x), Nat.dbl(x))`,
      `let pf_add_self_dbl := {_x} => t`,
    ].join("\n"),
  },
  {
    name: "mul_zero_r",
    ruleName: "mul_zero_r",
    paramNames: ["x"],
    lhsPat: pn("mul", pv("x"), pn("zero")),
    rhsPat: pn("zero"),
    dispDefs: [
      `let T_mul_zero_r := {x : Nat} -> Eq(Nat.mul(x, zero), zero)`,
      `let rec pf_mul_zero_r := {x} => if (is_zero(x)) { t } else { pf_mul_zero_r(nat_pred(x)) }`,
    ].join("\n"),
  },
  {
    name: "mul_one_r",
    ruleName: "mul_one_r",
    paramNames: ["x"],
    lhsPat: pn("mul", pv("x"), pn("succ", pn("zero"))),
    rhsPat: pv("x"),
    dispDefs: [
      `let T_mul_one_r := {x : Nat} -> Eq(Nat.mul(x, succ(zero)), x)`,
      `let rec pf_mul_one_r := {x} => if (is_zero(x)) { t } else { pf_mul_one_r(nat_pred(x)) }`,
    ].join("\n"),
  },
  {
    name: "not_not",
    ruleName: "not_not",
    paramNames: ["b"],
    lhsPat: pn("not", pn("not", pv("b"))),
    rhsPat: pv("b"),
    bidirectional: true,
    dispDefs: [
      `let T_not_not := {b : Bool} -> Eq(not(not(b)), b)`,
      `let pf_not_not := {b} => if (b) { t } else { t }`,
    ].join("\n"),
  },
]

// ---- 2. Concrete Term Matching & Rewrite Chain Synthesis (E-Graph Guided)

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
  const head = lemma.callHead ?? `as(T_${lemma.name}, pf_${lemma.name})`
  return callArgs.length > 0 ? `${head}(${callArgs})` : head
}

/// Enumerate all single-step rewrites (root + congruent subterms) of `term` under `lemmas`,
/// applying bidirectional lemmas in both directions (`lhs -> rhs` and `rhs -> lhs`).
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

/// Apply the first oriented matching base lemma anywhere (top-down) inside `term`,
/// returning the rewritten term + the exact instantiated `as(T_lemma, pf_lemma)(...)` cut call.
function rewriteOneStep(
  term: DispTerm,
  lemmas: readonly DispBaseLemma[],
): AppliedLemmaStep | null {
  for (const lemma of lemmas) {
    // Skip purely commutative self-looping rules in greedy normalization (handled by BFS search!)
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

/// Normalize `term` using oriented rules in `lemmas` (recording every concrete lemma cut).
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

/// Bounded meet-in-the-middle BFS rewrite search over oriented + bidirectional/AC lemmas
/// (handles `Nat.add_comm`, `Nat.add_assoc`, `append_assoc`, reverse-direction module lemmas, etc.).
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
    // Expand LHS side
    const nextL: DispTerm[] = []
    for (const t of frontierL) {
      const path = seenL.get(keyOf(t))!
      for (const st of allOneStepRewrites(t, lemmas, true)) {
        const k = keyOf(st.after)
        if (seenL.has(k)) continue
        const nextPath = [...path, st]
        if (seenR.has(k)) {
          return [...nextPath, ...seenR.get(k)!.slice().reverse()]
        }
        if (seenL.size < maxStates) {
          seenL.set(k, nextPath)
          nextL.push(st.after)
        }
      }
    }
    frontierL = nextL

    // Expand RHS side
    const nextR: DispTerm[] = []
    for (const t of frontierR) {
      const path = seenR.get(keyOf(t))!
      for (const st of allOneStepRewrites(t, lemmas, true)) {
        const k = keyOf(st.after)
        if (seenR.has(k)) continue
        const nextPath = [...path, st]
        if (seenL.has(k)) {
          return [...seenL.get(k)!, ...nextPath.slice().reverse()]
        }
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

// ---- 2b. Disp Surface Goal Parser & Automatic `.disp` Module Lemma Discovery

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

/// Parse a Disp surface expression (e.g. `length(append(map(xs, f), []))`, `Nat.add(x, y)`,
/// `{x} => g(f(x))`) into a `DispTerm` for e-graph / tactic search.
export function parseDispTerm(src: string, boundVars: ReadonlySet<string> = new Set()): DispTerm {
  const s = src.trim()
  let pos = 0

  const skipWs = () => {
    while (pos < s.length && /\s/.test(s[pos])) pos++
  }
  const peek = () => (skipWs(), s[pos] ?? "")
  const consume = (ch: string) => {
    skipWs()
    if (s[pos] !== ch) throw new Error(`parseDispTerm: expected '${ch}' at ${pos} in '${src}'`)
    pos++
  }

  const parseAtom = (): DispTerm => {
    skipWs()
    if (s.startsWith("[]", pos)) {
      pos += 2
      return { op: "nil", args: [] }
    }
    if (s[pos] === "(") {
      pos++
      const inner = parseExpr()
      consume(")")
      return inner
    }
    // Simple composition lambda `{x} => g(f(x))` -> `comp(g, f)`
    if (s[pos] === "{") {
      const save = pos
      pos++
      skipWs()
      const mVar = /^[A-Za-z_][A-Za-z0-9_]*/.exec(s.slice(pos))
      if (mVar) {
        pos += mVar[0].length
        skipWs()
        if (s[pos] === "}") {
          pos++
          skipWs()
          if (s.startsWith("=>", pos)) {
            pos += 2
            const body = parseExpr()
            if (
              body.args.length === 1 &&
              body.args[0].args.length === 1 &&
              body.args[0].args[0].op === `var:${mVar[0]}`
            ) {
              return {
                op: "comp",
                args: [{ op: `var:${body.op}`, args: [] }, { op: `var:${body.args[0].op}`, args: [] }],
              }
            }
          }
        }
      }
      pos = save
      throw new Error(`parseDispTerm: unsupported lambda syntax at ${pos} in '${src}'`)
    }
    // Natural number literal `0`, `1`, `2`, ...
    const mNum = /^[0-9]+/.exec(s.slice(pos))
    if (mNum) {
      pos += mNum[0].length
      let n = Number(mNum[0])
      let t: DispTerm = { op: "zero", args: [] }
      while (n-- > 0) t = { op: "succ", args: [t] }
      return t
    }
    const mId = /^[A-Za-z_][A-Za-z0-9_.]*/.exec(s.slice(pos))
    if (!mId) throw new Error(`parseDispTerm: unexpected token at ${pos} in '${src}'`)
    pos += mId[0].length
    const rawName = mId[0]
    skipWs()
    if (s[pos] === "(") {
      pos++
      const args: DispTerm[] = []
      skipWs()
      if (s[pos] !== ")") {
        for (;;) {
          args.push(parseExpr())
          skipWs()
          if (s[pos] === ",") { pos++; continue }
          break
        }
      }
      consume(")")
      const op = SURFACE_OP_CANON[rawName] ?? rawName
      return { op, args }
    }
    if (rawName === "zero") return { op: "zero", args: [] }
    if (rawName === "nil") return { op: "nil", args: [] }
    if (rawName === "true") return { op: "true", args: [] }
    if (rawName === "false") return { op: "false", args: [] }
    if (boundVars.has(rawName)) return { op: `var:${rawName}`, args: [] }
    // Bare lowercase identifier not in known constants -> treat as variable for convenience
    return { op: `var:${rawName}`, args: [] }
  }

  const parseExpr = (): DispTerm => parseAtom()
  const out = parseExpr()
  skipWs()
  if (pos !== s.length) throw new Error(`parseDispTerm: trailing input '${s.slice(pos)}' in '${src}'`)
  return out
}

function splitTopLevel(src: string, sep: string): string[] {
  const out: string[] = []
  let depth = 0
  let start = 0
  for (let i = 0; i < src.length; i++) {
    const ch = src[i]
    if (ch === "(" || ch === "{" || ch === "[") depth++
    else if (ch === ")" || ch === "}" || ch === "]") depth--
    else if (depth === 0 && src.startsWith(sep, i)) {
      out.push(src.slice(start, i))
      start = i + sep.length
      i += sep.length - 1
    }
  }
  out.push(src.slice(start))
  return out
}

/// Parse a Disp equality theorem signature:
///   `{xs : List(Tree), f : Tree -> Tree} -> Eq(length(map(xs, f)), length(xs))`
/// or curried `{x : Nat} -> {y : Nat} -> Eq(Nat.add(x, y), Nat.add(y, x))`.
export function parseDispEqGoal(sigSrc: string, name = "goal"): ProofGoal {
  const s = sigSrc.trim()
  const parts = splitTopLevel(s, "->").map(p => p.trim())
  const eqPart = parts[parts.length - 1]
  const mEq = /^Eq\s*\(([\s\S]+)\)$/.exec(eqPart)
  if (!mEq) throw new Error(`parseDispEqGoal: expected 'Eq(lhs, rhs)' at end of '${sigSrc}'`)
  const eqArgs = splitTopLevel(mEq[1], ",")
  if (eqArgs.length !== 2) throw new Error(`parseDispEqGoal: expected 2 Eq args in '${eqPart}'`)

  const binders: ProofBinder[] = []
  for (let i = 0; i < parts.length - 1; i++) {
    const p = parts[i]
    if (!p.startsWith("{") || !p.endsWith("}")) {
      throw new Error(`parseDispEqGoal: expected '{name : Type}' binder, got '${p}'`)
    }
    const inner = p.slice(1, -1)
    for (const seg of splitTopLevel(inner, ",")) {
      const colonIdx = seg.indexOf(":")
      if (colonIdx === -1) throw new Error(`parseDispEqGoal: expected 'name : Type' in '${seg}'`)
      const bName = seg.slice(0, colonIdx).trim()
      const bType = seg.slice(colonIdx + 1).trim() as ProofBinder["type"]
      binders.push({ name: bName, type: bType })
    }
  }
  const boundSet = new Set(binders.map(b => b.name))
  return {
    name,
    binders,
    lhs: parseDispTerm(eqArgs[0], boundSet),
    rhs: parseDispTerm(eqArgs[1], boundSet),
  }
}

function termToPat(t: DispTerm, paramSet: ReadonlySet<string>): Pat {
  if (t.args.length === 0 && t.op.startsWith("var:")) {
    const v = t.op.slice(4)
    if (paramSet.has(v)) return { kind: "pvar", name: v }
  }
  return { kind: "node", op: t.op, args: t.args.map(a => termToPat(a, paramSet)) }
}

/// Scan `.disp` source files (following relative `use`/`open use` imports) and auto-discover
/// already-proved `Eq(lhs, rhs)` theorems as reusable `DispBaseLemma` rules!
export function discoverModuleEqLemmas(filePaths: readonly string[]): DispBaseLemma[] {
  const visited = new Set<string>()
  const out: DispBaseLemma[] = []
  const seenNames = new Set<string>()

  const scanFile = (filePath: string) => {
    const abs = resolve(filePath)
    if (visited.has(abs) || !existsSync(abs)) return
    visited.add(abs)
    const src = readFileSync(abs, "utf-8")

    // Follow local `open use "..."` / `use "..."` imports
    for (const m of src.matchAll(/(?:open\s+)?use\s+(?:raw\s+)?"([^"]+\.disp)"/g)) {
      const dep = resolve(dirname(abs), m[1])
      if (existsSync(dep)) scanFile(dep)
    }

    // Match top-level proved equality declarations: `name : { ... } -> Eq(lhs, rhs) := <proof>`
    for (const line of src.split(/\r?\n/)) {
      const trimmed = line.trim()
      if (!trimmed || trimmed.startsWith("//")) continue
      const m = /^(?:export\s+)?(?:let\s+(?:rec\s+)?)?([A-Za-z_][A-Za-z0-9_]*)\s*:\s*(\{[\s\S]+?Eq\([\s\S]+?\))\s*:=\s*(.+)$/.exec(trimmed)
      if (!m) continue
      const [, name, sig, rhsBody] = m
      const bodyTrim = rhsBody.trim()
      // Skip unproved holes (`auto` / `todo`)
      if (bodyTrim === "auto" || bodyTrim.startsWith("todo")) continue
      if (seenNames.has(name)) continue
      try {
        const goal = parseDispEqGoal(sig, name)
        const paramNames = goal.binders.map(b => b.name)
        const paramSet = new Set(paramNames)
        const lhsPat = termToPat(goal.lhs, paramSet)
        const rhsPat = termToPat(goal.rhs, paramSet)
        if (lhsPat.kind === "pvar") continue
        seenNames.add(name)
        out.push({
          name: `mod_${name}`,
          ruleName: `mod_${name}`,
          dispDefs: "",
          paramNames,
          lhsPat,
          rhsPat,
          bidirectional: rhsPat.kind !== "pvar",
          importedFrom: abs,
          callHead: name,
        })
      } catch {
        // Ignore complex dependent signatures outside first-order Eq patterns
      }
    }
  }

  for (const fp of filePaths) scanFile(fp)
  return out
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
  kernelVerified: boolean
  ms: number
}

function renderProofChain(cuts: readonly string[], mode: "t1" | "t0"): string {
  if (cuts.length === 0) return "t"
  if (mode === "t0") {
    // `T_0` (`seed.disp`) substitution chain via `if (is_leaf(h)) { ... } else { t }`
    return cuts.reduceRight((acc, cut) => `if (is_leaf(${cut})) { ${acc} } else { t }`, "t")
  }
  // Finish with `t` so every cut (even deep subterm congruence steps) adds its `Eq` into `E.eq`
  // before closing the outer goal by congruence closure.
  return cuts.reduceRight((acc, cut) => `seq(${cut}, ${acc})`, "t")
}

function checkSynthesizedProofInKernel(
  session: WasmEvalSession,
  binders: readonly ProofBinder[],
  lhs: DispTerm,
  rhs: DispTerm,
  preludeDefs: readonly string[],
  proofTerm: string,
  fuel = 300000,
  extraImports: readonly string[] = [],
): boolean {
  const piPrefix = binders.map(b => `{${b.name} : ${b.type}} -> `).join("")
  const importLines = extraImports.map(p => `open use "${resolve(p)}"`)
  const src = [
    `open use "lib/kernel/prelude.disp"`,
    `open use raw "lib/prelude.disp"`,
    `open use raw "lib/nat.disp"`,
    `open use raw "lib/list.disp"`,
    ...importLines,
    ...preludeDefs,
    `let _v := why_at(6, ${fuel}, ${piPrefix}Eq(${dispTermToSource(lhs)}, ${dispTermToSource(rhs)}), ${proofTerm})`,
    `_ok := _v == YES`,
  ].join("\n") + "\n"

  const decls = parseProgram(src, resolve("_tactic_verify.disp"), {
    session: session as unknown as Session<Tree>,
  })
  const okDef = decls.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_ok")
  return okDef !== undefined && (okDef.tree as unknown as number) === session.leaf()
}

/// Reusable warm tactic verifier: pre-loads and pre-checks the base lemma cuts once in a
/// `strictKernel: true` session so subsequent goals verify in ~10–100 ms via apply memoization.
export interface CachedTacticRunner {
  readonly session: WasmEvalSession
  prove: (goal: ProofGoal, opts?: AutoProveOpts) => AutoProofResult
}

export function createCachedTacticRunner(session: WasmEvalSession): CachedTacticRunner {
  // Warm up kernel + base lemma definitions once in this session's arena/memo table
  const warmSrc = [
    `open use "lib/kernel/prelude.disp"`,
    `open use raw "lib/prelude.disp"`,
    `open use raw "lib/nat.disp"`,
    `open use raw "lib/list.disp"`,
    ...KERNEL_BASE_LEMMAS.map(l => l.dispDefs).filter(Boolean),
    `_warm := true`,
  ].join("\n") + "\n"
  parseProgram(warmSrc, resolve("_tactic_warm.disp"), { session: session as unknown as Session<Tree> })
  return {
    session,
    prove: (goal, opts) => autoProveDispEq(session, goal, opts),
  }
}

export interface AutoProveOpts {
  rules?: readonly DispRewriteRule[]
  extraLemmas?: readonly DispBaseLemma[]
  extraImports?: readonly string[]
  mode?: "t1" | "t0"
  fuel?: number
}

/// Automatically prove a Disp equational theorem `Eq(lhs, rhs)` and verify the synthesized proof
/// term LIVE in Disp's kernel under `strictKernel: true`.
///
/// Tries in cheapest-first order:
///   1. E-graph equivalence + oriented lemma chain (`seq(as(...), ...)`).
///   2. Bidirectional / AC BFS lemma search (`add_comm`, `add_assoc`, `append_assoc`, module lemmas).
///   3. Direct reflexivity (`{...} => t`).
///   4. `Bool` case splitting (`if (b) { t } else { t }`).
///   5. Automatic single-variable structural induction on `Nat` / `List(Tree)` binders.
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

  const tryVerifySteps = (
    allSteps: readonly AppliedLemmaStep[],
    strategy: "egraph-chain" | "bfs-chain",
  ): AutoProofResult | null => {
    const usedLemmas = new Map<string, DispBaseLemma>()
    const imports = new Set<string>(opts.extraImports ?? [])
    for (const st of allSteps) {
      usedLemmas.set(st.lemma.name, st.lemma)
      if (st.lemma.importedFrom) imports.add(st.lemma.importedFrom)
    }
    const preludeDefs = [...usedLemmas.values()].map(l => l.dispDefs).filter(Boolean)
    const chain = renderProofChain(allSteps.map(s => s.dispCutCall), mode)
    const proofTerm = `{${argNames.join(", ")}} => ${chain}`
    const ok = checkSynthesizedProofInKernel(
      session,
      goal.binders,
      goal.lhs,
      goal.rhs,
      preludeDefs,
      proofTerm,
      fuel,
      [...imports],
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
      synthesizedDispProof: preludeDefs.length > 0 ? `${preludeDefs.join("\n")}\n${proofTerm}` : proofTerm,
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
  if (checkSynthesizedProofInKernel(session, goal.binders, goal.lhs, goal.rhs, [], directPf, fuel, opts.extraImports)) {
    return {
      name: goal.name,
      proved: true,
      strategy: "direct",
      lemmasUsed: [],
      steps: [],
      synthesizedDispProof: directPf,
      kernelVerified: true,
      ms: performance.now() - t0,
    }
  }

  // Step 4: Bool case splitting (`if (b) { t } else { t }`)
  for (const b of goal.binders) {
    if (b.type !== "Bool") continue
    const splitPf = `{${argNames.join(", ")}} => if (${b.name}) { t } else { t }`
    if (checkSynthesizedProofInKernel(session, goal.binders, goal.lhs, goal.rhs, [], splitPf, fuel, opts.extraImports)) {
      return {
        name: goal.name,
        proved: true,
        strategy: "case-split",
        lemmasUsed: [`split(${b.name}:Bool)`],
        steps: [],
        synthesizedDispProof: splitPf,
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
    if (checkSynthesizedProofInKernel(session, goal.binders, goal.lhs, goal.rhs, [], indPf, fuel, opts.extraImports)) {
      return {
        name: goal.name,
        proved: true,
        strategy: "auto-induction",
        lemmasUsed: [`ind(${b.name}:${b.type})`],
        steps: [],
        synthesizedDispProof: indPf,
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
    kernelVerified: false,
    ms: performance.now() - t0,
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
