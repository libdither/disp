// Tier 3: Rule Distillation & LILO-style AutoDoc (Enumo soundness discipline).
//
// Any candidate rewrite rule proposed by an LLM (`fable` / `opus`) is treated as UNTRUSTED:
//   1. Parsed from egg s-expression syntax and checked for unbound RHS variables.
//   2. Compiled to two tiny Wasm-0/1 functions (lhs vs rhs) and fuzzed on 1,000 edge + random
//      inputs via `wasm-eval` (exact status + value parity, catching DivZero & overflow bugs).
//   3. Rejected immediately with its counterexample if ANY input disagrees.
//   4. Admitted to `rules.json` ONLY as `certified: false` (speculative tier) unless formally
//      proved in disp's kernel — so an unproved rule can NEVER poison proof-carrying runs.

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Session } from "../../../src/eval/types.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { BIN_OPS, U64_MAX, W, buildWFunc, formatWFunc, instrCount, readStr, treeBuilder, type BinOp, type WFunc, type WInstr } from "./ast.js"
import type { AutoDocEntry, KnowledgeState, RuleEntry } from "./archive.js"

export interface CandidateRule {
  name: string
  lhs: string
  rhs: string
  doc?: string
  domain?: "u64" | "tree" | "mixed"
}

export interface RuleValidation {
  rule: CandidateRule
  accepted: boolean
  reason?: string
  testedInputs: number
  counterexample?: string
}

// ---- Minimal egg WExpr s-expression parser -> WInstr[]

type SExpr = string | SExpr[]

function parseSExpr(src: string): SExpr | null {
  const toks = src.replace(/\(/g, " ( ").replace(/\)/g, " ) ").trim().split(/\s+/).filter(Boolean)
  if (toks.length === 0) return null
  let pos = 0
  const read = (): SExpr | null => {
    if (pos >= toks.length) return null
    const tok = toks[pos++]
    if (tok === ")") return null
    if (tok !== "(") return tok
    const list: SExpr[] = []
    while (pos < toks.length && toks[pos] !== ")") {
      const x = read()
      if (x === null) return null
      list.push(x)
    }
    if (pos >= toks.length || toks[pos] !== ")") return null
    pos++
    return list
  }
  const out = read()
  return pos === toks.length ? out : null
}

const OP_MAP: Record<string, BinOp> = {
  add: "Add", sub: "Sub", mul: "Mul", div_u: "DivU", rem_u: "RemU",
  and: "And", or: "Or", xor: "Xor", shl: "Shl", shr_u: "ShrU",
  eq: "Eq", lt_u: "LtU", le_u: "LeU",
}

const TREE_UNARY = new Set(["ttag", "tchild0", "tchild1", "tmkstem"])
const TREE_BINARY = new Set(["tmkfork", "teq"])

function collectVars(s: SExpr, out: Set<string>, usesTree: { v: boolean }): boolean {
  if (typeof s === "string") {
    if (s.startsWith("?")) out.add(s)
    else if (s === "tleaf") usesTree.v = true
    else if (!/^\d+$/.test(s)) return false
    return true
  }
  if (s.length === 0 || typeof s[0] !== "string") return false
  const head = s[0]
  if (head === "lget") return s.length === 2 && typeof s[1] === "string" && /^\d+$/.test(s[1])
  if (head in OP_MAP) return s.length === 3 && collectVars(s[1], out, usesTree) && collectVars(s[2], out, usesTree)
  if (head === "if") return s.length === 4 && collectVars(s[1], out, usesTree) && collectVars(s[2], out, usesTree) && collectVars(s[3], out, usesTree)
  if (TREE_UNARY.has(head)) { usesTree.v = true; return s.length === 2 && collectVars(s[1], out, usesTree) }
  if (TREE_BINARY.has(head)) { usesTree.v = true; return s.length === 3 && collectVars(s[1], out, usesTree) && collectVars(s[2], out, usesTree) }
  return false
}

function compileSExpr(s: SExpr, varIdx: Map<string, number>): WInstr[] | null {
  if (typeof s === "string") {
    if (s.startsWith("?")) {
      const idx = varIdx.get(s)
      return idx === undefined ? null : [W.lget(idx)]
    }
    if (s === "tleaf") return [W.tleaf]
    if (/^\d+$/.test(s)) return [W.const(BigInt(s))]
    return null
  }
  const head = s[0] as string
  if (head === "lget") return [W.lget(Number(s[1]))]
  if (head in OP_MAP) {
    const a = compileSExpr(s[1], varIdx), b = compileSExpr(s[2], varIdx)
    return a && b ? [...a, ...b, W.bin(OP_MAP[head])] : null
  }
  if (head === "if") {
    const c = compileSExpr(s[1], varIdx), t = compileSExpr(s[2], varIdx), e = compileSExpr(s[3], varIdx)
    return c && t && e ? [...c, W.if(t, e)] : null
  }
  if (TREE_UNARY.has(head)) {
    const a = compileSExpr(s[1], varIdx)
    const op = head === "ttag" ? W.ttag : head === "tchild0" ? W.tchild0 : head === "tchild1" ? W.tchild1 : W.tmkstem
    return a ? [...a, op] : null
  }
  if (TREE_BINARY.has(head)) {
    const a = compileSExpr(s[1], varIdx), b = compileSExpr(s[2], varIdx)
    const op = head === "tmkfork" ? W.tmkfork : W.teq
    return a && b ? [...a, ...b, op] : null
  }
  return null
}

function prng(seed: bigint) {
  let s = seed & U64_MAX
  return () => {
    s = (s * 6364136223846793005n + 1442695040888963407n) & U64_MAX
    return s
  }
}

/// Fuzz-validate a candidate rewrite rule on `numInputs` edge + random inputs via `wasm-eval`.
export function validateRule(session: WasmEvalSession, rule: CandidateRule, numInputs = 1000): RuleValidation {
  const lhsAst = parseSExpr(rule.lhs), rhsAst = parseSExpr(rule.rhs)
  if (!lhsAst || !rhsAst) return { rule, accepted: false, reason: "malformed s-expression", testedInputs: 0 }
  const lhsVars = new Set<string>(), rhsVars = new Set<string>()
  const usesTree = { v: rule.domain === "tree" }
  if (!collectVars(lhsAst, lhsVars, usesTree) || !collectVars(rhsAst, rhsVars, usesTree))
    return { rule, accepted: false, reason: "unknown operator or bad arity in rule", testedInputs: 0 }
  for (const v of rhsVars)
    if (!lhsVars.has(v)) return { rule, accepted: false, reason: `unbound RHS variable ${v}`, testedInputs: 0 }

  const vars = [...lhsVars].sort()
  if (vars.length > 4) return { rule, accepted: false, reason: "more than 4 pattern variables", testedInputs: 0 }
  const varIdx = new Map(vars.map((v, i) => [v, i]))
  const lhsBody = compileSExpr(lhsAst, varIdx), rhsBody = compileSExpr(rhsAst, varIdx)
  if (!lhsBody || !rhsBody) return { rule, accepted: false, reason: "failed to compile rule to Wasm-0", testedInputs: 0 }

  const isTree = usesTree.v
  const lhsFn: WFunc = isTree ? W.tfunc(vars.length, 0, 0, lhsBody) : W.func(vars.length, 0, 0, lhsBody)
  const rhsFn: WFunc = isTree ? W.tfunc(vars.length, 0, 0, rhsBody) : W.func(vars.length, 0, 0, rhsBody)
  const b = treeBuilder(session)
  const lhsH = b.func(lhsFn), rhsH = b.func(rhsFn)
  const next = prng(0x71e5_c0de_1234n + BigInt(rule.name.length))

  if (!isTree) {
    const edges = [0n, 1n, 2n, 3n, 4n, 7n, 8n, 15n, 63n, 64n, 1n << 32n, 1n << 63n, U64_MAX - 1n, U64_MAX]
    const inputs: bigint[][] = []
    if (vars.length === 0) inputs.push([])
    else if (vars.length === 1) {
      for (const e of edges) inputs.push([e])
      while (inputs.length < numInputs) inputs.push([next()])
    } else {
      for (let i = 0; i < Math.min(edges.length, 8); i++)
        for (let j = 0; j < Math.min(edges.length, 8); j++) {
          const row = [edges[i], edges[j]]
          while (row.length < vars.length) row.push(edges[(i + j) % edges.length])
          inputs.push(row)
        }
      while (inputs.length < numInputs) inputs.push(vars.map(() => next()))
    }
    let tested = 0
    for (const args of inputs) {
      tested++
      const ml = session.wasmMeasure(lhsH, args, [], 200, 1)
      const mr = session.wasmMeasure(rhsH, args, [], 200, 1)
      if (!ml || !mr) return { rule, accepted: false, reason: "wasmMeasure rejected rule", testedInputs: tested }
      if (ml.status !== mr.status || (ml.status === "Done" && ml.value !== mr.value)) {
        return {
          rule,
          accepted: false,
          reason: `unsound on (${args.join(", ")})`,
          testedInputs: tested,
          counterexample: `args=(${args.join(", ")}) lhs=${ml.status}:${ml.value} rhs=${mr.status}:${mr.value}`,
        }
      }
    }
    return { rule, accepted: true, testedInputs: tested }
  }

  // Tree-domain fuzzing over leaves, stems, forks, Nats, and small lists
  const pool: number[] = [
    b.leaf,
    session.stem(b.leaf),
    session.stem(session.stem(b.leaf)),
    b.pair(b.leaf, b.leaf),
    b.nat(2),
    b.nat(5),
    b.list([b.leaf, session.stem(b.leaf), b.nat(2)]),
    b.pair(session.stem(b.leaf), b.pair(b.leaf, session.stem(b.leaf))),
  ]
  for (let i = 0; i < 24; i++) {
    const kind = Number(next() % 3n)
    if (kind === 0) pool.push(b.leaf)
    else if (kind === 1) pool.push(session.stem(pool[Number(next() % BigInt(pool.length))]))
    else pool.push(b.pair(pool[Number(next() % BigInt(pool.length))], pool[Number(next() % BigInt(pool.length))]))
  }
  const treeCases = Math.min(numInputs, 256)
  let tested = 0
  for (let k = 0; k < treeCases; k++) {
    tested++
    const args = vars.map((_, idx) => pool[(k + idx * 7 + Number(next() % BigInt(pool.length))) % pool.length])
    const ml = session.wasmMeasureTree(lhsH, args, [], 200, 1)
    const mr = session.wasmMeasureTree(rhsH, args, [], 200, 1)
    if (!ml || !mr) return { rule, accepted: false, reason: "wasmMeasureTree rejected rule", testedInputs: tested }
    if (ml.status !== mr.status || (ml.status === "Done" && !session.equal!(ml.valueHandle, mr.valueHandle))) {
      return {
        rule,
        accepted: false,
        reason: `unsound on tree case #${k}`,
        testedInputs: tested,
        counterexample: `case#${k} lhs=${ml.status} rhs=${mr.status}`,
      }
    }
  }
  return { rule, accepted: true, testedInputs: tested }
}

/// Validate candidate rules and promote accepted ones into `state.rules` as `certified: false` (speculative tier).
export function distillRules(
  session: WasmEvalSession,
  state: KnowledgeState,
  candidates: CandidateRule[],
  fuzzInputs = 1000,
): { accepted: RuleEntry[]; rejected: RuleValidation[] } {
  const accepted: RuleEntry[] = []
  const rejected: RuleValidation[] = []
  const existing = new Set(state.rules.map(r => `${r.lhs} => ${r.rhs}`))
  const usedNames = new Set(state.rules.map(r => r.name))
  for (const c of candidates) {
    const key = `${c.lhs} => ${c.rhs}`
    if (existing.has(key)) continue
    const v = validateRule(session, c, fuzzInputs)
    if (!v.accepted) {
      rejected.push(v)
      continue
    }
    const baseName = c.name.replace(/[^a-zA-Z0-9_-]/g, "_").slice(0, 44) || `rule_${state.rules.length}`
    let uniqueName = baseName
    let suffix = 2
    while (usedNames.has(uniqueName)) {
      uniqueName = `${baseName}_${suffix++}`
    }
    const entry: RuleEntry = {
      name: uniqueName,
      lhs: c.lhs,
      rhs: c.rhs,
      certified: false, // Enumo discipline: fuzzed-only rules stay speculative until formally kernel-proved
      doc: c.doc ?? "",
      domain: c.domain ?? (c.lhs.includes("t") && /t(leaf|tag|child|mk|eq)/.test(c.lhs) ? "tree" : "u64"),
      verifiedInputs: v.testedInputs,
      source: "llm",
    }
    state.rules.push(entry)
    existing.add(key)
    usedNames.add(uniqueName)
    accepted.push(entry)
  }
  return { accepted, rejected }
}

/// Record a LILO-style AutoDoc description of a verified winner into `state.docs`.
export function recordAutoDoc(state: KnowledgeState, name: string, fn: WFunc, summary: string): AutoDocEntry {
  const entry: AutoDocEntry = {
    id: `doc_${name}`,
    name,
    summary,
    example: formatWFunc(fn),
    arity: fn.arity,
    isTree: !!fn.isTree,
    ops: instrCount(fn),
  }
  state.docs[name] = entry
  return entry
}

// ---- Kernel formal certification of distilled straight-line tree rewrite rules

export interface RuleCertResult {
  name: string
  certified: boolean
  ms: number
  reason?: string
}

/// Attempt to formally kernel-certify each straight-line `egg` rewrite rule in `rules`
/// via `lib/wasm/proofs.disp`'s `certify_wt_rule{0..3}`. Promotes proved rules in-place
/// from `certified: false` -> `certified: true`; unproved rules stay `certified: false`.
export function certifyRulesWithKernel(
  session: WasmEvalSession,
  rules: RuleEntry[],
): RuleCertResult[] {
  const boot = parseProgram(
    [
      `open use "lib/kernel/prelude.disp"`,
      `open use raw "lib/prelude.disp"`,
      `open use raw "lib/wasm/eval.disp"`,
      `let rec _succs := {n} => if (is_zero(n)) { {e} => e } else { let m := _succs(nat_pred(n)); {e} => succ(m(e)) }`,
      `let _ans := {r} => { let (st, res, _) := r; pair(st, res) }`,
      `_r0 := {lhs, rhs, n} => { let rl := Wasm.load(lhs); let rr := Wasm.load(rhs); let fn := _succs(n); why_at(CHECK_DEPTH, 250000, {extra : Tree} -> Eq(_ans(rl(Wasm.binops, pair(pair([], []), fn(extra)))), _ans(rr(Wasm.binops, pair(pair([], []), fn(extra))))), {_extra} => t) }`,
      `_r1 := {lhs, rhs, n} => { let rl := Wasm.load(lhs); let rr := Wasm.load(rhs); let fn := _succs(n); why_at(CHECK_DEPTH, 250000, {x : Tree} -> {extra : Tree} -> Eq(_ans(rl(Wasm.binops, pair(pair([x], []), fn(extra)))), _ans(rr(Wasm.binops, pair(pair([x], []), fn(extra))))), {_x, _extra} => t) }`,
      `_r2 := {lhs, rhs, n} => { let rl := Wasm.load(lhs); let rr := Wasm.load(rhs); let fn := _succs(n); why_at(CHECK_DEPTH, 250000, {x : Tree} -> {y : Tree} -> {extra : Tree} -> Eq(_ans(rl(Wasm.binops, pair(pair([x, y], []), fn(extra)))), _ans(rr(Wasm.binops, pair(pair([x, y], []), fn(extra))))), {_x, _y, _extra} => t) }`,
      `_r3 := {lhs, rhs, n} => { let rl := Wasm.load(lhs); let rr := Wasm.load(rhs); let fn := _succs(n); why_at(CHECK_DEPTH, 250000, {x : Tree} -> {y : Tree} -> {z : Tree} -> {extra : Tree} -> Eq(_ans(rl(Wasm.binops, pair(pair([x, y, z], []), fn(extra)))), _ans(rr(Wasm.binops, pair(pair([x, y, z], []), fn(extra))))), {_x, _y, _z, _extra} => t) }`,
      `_yes := YES`,
    ].join("\n") + "\n",
    resolve("cert_rules_boot.disp"),
    { session: session as unknown as Session<Tree> },
  )
  const by = new Map(
    boot.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
  )
  const certs = [by.get("_r0")!, by.get("_r1")!, by.get("_r2")!, by.get("_r3")!]
  const yesH = by.get("_yes")!
  const b = treeBuilder(session)
  const out: RuleCertResult[] = []

  for (const rule of rules) {
    const t0 = performance.now()
    const lhsS = parseSExpr(rule.lhs), rhsS = parseSExpr(rule.rhs)
    if (!lhsS || !rhsS) {
      out.push({ name: rule.name, certified: false, ms: performance.now() - t0, reason: "parse error" })
      continue
    }
    const lv = new Set<string>(), rv = new Set<string>()
    const usesTree = { v: false }
    if (!collectVars(lhsS, lv, usesTree) || !collectVars(rhsS, rv, usesTree)) {
      out.push({ name: rule.name, certified: false, ms: performance.now() - t0, reason: "unsupported op" })
      continue
    }
    const vars = [...lv].sort()
    if (vars.length > 3 || [...rv].some(v => !lv.has(v))) {
      out.push({ name: rule.name, certified: false, ms: performance.now() - t0, reason: "arity > 3 or unbound var" })
      continue
    }
    const varIdx = new Map(vars.map((v, i) => [v, i]))
    const li = compileSExpr(lhsS, varIdx), ri = compileSExpr(rhsS, varIdx)
    if (!li || !ri) {
      out.push({ name: rule.name, certified: false, ms: performance.now() - t0, reason: "compile failed" })
      continue
    }
    const lhsFn = W.tfunc(vars.length, 0, 0, li)
    const rhsFn = W.tfunc(vars.length, 0, 0, ri)
    const lhsH = buildWFunc(session, lhsFn)
    const rhsH = buildWFunc(session, rhsFn)
    const fuelN = Math.max(instrCount(lhsFn), instrCount(rhsFn)) + 2
    const certFn = certs[vars.length]
    const verdict = session.apply(session.apply(session.apply(certFn, lhsH), rhsH), b.nat(fuelN))
    const ok = session.equal!(verdict, yesH)
    if (ok) rule.certified = true
    out.push({
      name: rule.name,
      certified: ok,
      ms: performance.now() - t0,
      ...(ok ? {} : { reason: readStr(session, verdict) ?? "kernel rejected" }),
    })
  }
  return out
}

export interface DispProofSpec {
  /// Optional helper `let` definitions needed by the spec/proof (e.g. `let rec add_acc := ...`).
  prelude?: string
  /// Disp type / equality theorem to verify (e.g. `{a : Nat} -> {b : Nat} -> Eq(add_acc(a, b), Nat.add(a, b))`).
  specExpr: string
  /// Disp proof term inhabiting `specExpr` (e.g. `pf_add_acc`).
  proofTerm: string
  /// Claimed certificate tier if accepted by the disp kernel.
  kind: "kernel-certified" | "kernel-step-and-inductive"
}

export interface DispProofCheck {
  accepted: boolean
  reason: string
  ms: number
}

/// Kernel-check an LLM-emitted disp proof term `(specExpr, proofTerm)` via `why_at`
/// against `lib/kernel/prelude.disp`, `lib/nat.disp`, `lib/list.disp`, and `lib/wasm/proofs.disp`.
export function verifyDispProof(session: WasmEvalSession, proof: DispProofSpec): DispProofCheck {
  const t0 = performance.now()
  try {
    const src = [
      `open use "lib/kernel/prelude.disp"`,
      `open use "lib/nat.disp"`,
      `open use "lib/list.disp"`,
      `open use "lib/wasm/proofs.disp"`,
      proof.prelude ? proof.prelude.trim() : "",
      `_verdict := why_at(CHECK_DEPTH, CHECK_FUEL, ${proof.specExpr}, ${proof.proofTerm})`,
      `_yes := YES`,
    ].filter(Boolean).join("\n") + "\n"
    const decls = parseProgram(src, resolve("verify_llm_proof.disp"), {
      session: session as unknown as Session<Tree>,
    })
    const by = new Map(
      decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )
    const v = by.get("_verdict")!
    const y = by.get("_yes")!
    const ok = session.equal!(v, y)
    return {
      accepted: ok,
      reason: ok ? "yes" : (readStr(session, v) ?? "kernel did not accept proof term"),
      ms: performance.now() - t0,
    }
  } catch (err) {
    return {
      accepted: false,
      reason: err instanceof Error ? err.message : String(err),
      ms: performance.now() - t0,
    }
  }
}

export { BIN_OPS }
