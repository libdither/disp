// Bridge 1: putting verified winners to work.
//
// Path A, at run time: `applyMorphisms` registers winners in a wasm-eval session's morphism table
// (`registerWasmMorphism`), so the eager reducer answers a definition's saturated applications
// with the program natively. The definition's own tree is untouched (`verifyReflectionInvariance`
// checks), and a run that does not finish (a trap, OOB) is answered by reducing the definition.
// Tree winners are registered DOMAIN-GUARDED (`guardTreeDomain`): the loop also traps on a stem
// or, for a Nat, on a fork whose left child is not the leaf, so off-domain arguments fall back
// to the definition instead of getting the loop's answer.
//
// `wtHasTagEvalHandle` is a hand-written program for lib/wasm/morphism.disp's
// `has_tag_spec("EvalHandle", v)` (does any fork in v have "EvalHandle" as its left child?):
// depth first, right children waiting in memory, the tag compared code point by code point,
// with no tree built.
//
// Path B, in source: `emitLibOptDisp` writes a .opt.disp overlay rebinding Nat.add, List.len and
// List.rev through their `guard`s (`{ new := loop; proof := pf }`) to single-triage accumulator
// loops read off the winners' Wasm loops, each with its induction proof (helper lemmas cut in
// with `as(T, pf)`), plus `wasm_morphism_manifest`, the winners' own
// wt_func(...) source, which `applyOptManifest` registers. `emitU64CertDisp` writes the word
// winners with their proofs.disp kernel checks.

import { mkdirSync, writeFileSync } from "node:fs"
import { dirname, join, relative } from "node:path"
import { fileURLToPath } from "node:url"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { W, buildWFunc, buildWModule, dispSource, formatWFunc, instrCount, isWModule, type WFunc, type WInstr, type WModule } from "./ast.js"
import { CERT_RANK, maxPathOps, peelShape, type CertKind, type Target } from "./verifier.js"
import { hashTreeHandle, type ProofReceipt, type RefinementStore, type StoredView, type ViewMetrics } from "../../../src/opt/store.js"

const REPO = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..")

// ---- Path A: the morphism table

export interface MorphismBinding {
  name: string
  /// the definition's handle (what callers apply)
  spec: number
  /// the program: a handle, or a WFunc built in the session
  prog: number | WFunc
  arity: number
  certKind?: CertKind | null
}
export interface ApplyReport {
  registered: string[]
  skipped: { name: string; why: string }[]
}

/// Register each binding whose certificate is at least `minCertKind` (default: any verified one).
export function applyMorphisms(session: WasmEvalSession, bindings: MorphismBinding[], opts: { minCertKind?: CertKind } = {}): ApplyReport {
  const out: ApplyReport = { registered: [], skipped: [] }
  const min = opts.minCertKind ? CERT_RANK[opts.minCertKind] : -1
  for (const b of bindings) {
    if (min >= 0 && (b.certKind == null || CERT_RANK[b.certKind] < min)) {
      out.skipped.push({ name: b.name, why: `certificate ${b.certKind ?? "none"} is below ${opts.minCertKind}` })
      continue
    }
    const prog = typeof b.prog === "number" ? b.prog : buildWFunc(session, b.prog)
    if (session.registerWasmMorphism(b.spec, prog, b.arity)) out.registered.push(b.name)
    else out.skipped.push({ name: b.name, why: "not a program of that arity" })
  }
  return out
}

/// What reflection sees of a tree: its ternary and its shape.
const reflect = (s: WasmEvalSession, h: number) => ({ ternary: s.dumpTernary(h), tag: s.classify!(h).tag })
/// Run `register` and confirm `spec`'s tree reads the same before and after.
export function verifyReflectionInvariance(session: WasmEvalSession, spec: number, register: () => unknown = () => {}): { same: boolean; before: ReturnType<typeof reflect>; after: ReturnType<typeof reflect> } {
  const before = reflect(session, spec)
  register()
  const after = reflect(session, spec)
  return { same: before.ternary === after.ternary && before.tag === after.tag, before, after }
}

/// A tree peel loop that also traps on what its spec's domain lacks: a stem in a peeled local,
/// or (Nats) a fork whose left child is not the leaf. On the domain it runs as before.
export function guardTreeDomain(fn: WFunc, domain: "nat" | "list"): WFunc {
  const shape = peelShape(fn)
  if (!shape) throw new Error(`guardTreeDomain: not a peel loop: ${formatWFunc(fn)}`)
  const peeled = new Set<number>()
  const scan = (b: WInstr[]) => b.forEach((i, k) => { if (i.op === "TChild1" && b[k - 1]?.op === "LGet") peeled.add((b[k - 1] as { i: number }).i) })
  scan(shape.then)
  const checks: WInstr[] = []
  for (const i of peeled) {
    checks.push(W.lget(i), W.ttag, W.const(1), W.bin("Eq"), W.if([W.trap], []))
    if (domain === "nat") checks.push(W.lget(i), W.ttag, W.const(2), W.bin("Eq"), W.if([W.lget(i), W.tchild0, W.ttag, W.if([W.trap], [])], []))
  }
  const lp = fn.body[0] as { op: "Loop"; body: WInstr[] }
  return { ...fn, body: [W.loop([...checks, ...lp.body]), fn.body[1]] }
}

/// The test tag "EvalHandle" as code points.
export const TOK_SIG = [..."EvalHandle"].map(c => c.codePointAt(0)!)

/// lib/wasm/morphism.disp's `has_tag_spec("EvalHandle", v)` as a 1-argument WTFunc: true (the
/// leaf) when some fork in v has the list of Nats "EvalHandle" as its left child, else false
/// (stem(leaf)). Depth first; right children wait in a `memWords`-word stack ("OOB" past that,
/// so the definition answers).
/// The left child is compared code point by code point and left at the first mismatch; a fork
/// whose left child is the leaf (a Nat's succ) goes straight on to its right child.
/// Locals: 0 the node, 1 the stack height, 2 the string cursor, 3 a code point's Nat, 4 a count.
export function wtHasTagEvalHandle(memWords = 512): WFunc {
  const notTag = (i: number, tag: number, depth: number): WInstr[] =>
    tag === 0 ? [W.lget(i), W.ttag, W.brIf(depth)] : [W.lget(i), W.ttag, W.const(tag), W.bin("Sub"), W.brIf(depth)]
  // inside the `block` that a mismatch leaves (depth 0 there)
  const code = (c: number): WInstr[] => [
    ...notTag(2, 2, 0),
    W.lget(2), W.tchild0, W.lset(3),
    W.const(c), W.lset(4),
    W.block([W.loop([
      W.lget(4), W.const(0), W.bin("Eq"), W.brIf(1),
      ...notTag(3, 2, 2),
      W.lget(3), W.tchild0, W.ttag, W.brIf(2),
      W.lget(3), W.tchild1, W.lset(3),
      W.lget(4), W.const(1), W.bin("Sub"), W.lset(4),
      W.br(0),
    ])]),
    ...notTag(3, 0, 0),
    W.lget(2), W.tchild1, W.lset(2),
  ]
  return W.tfunc(1, 4, memWords, [
    // the word locals hold words from the start (every entry to the loop sees the same slot types)
    W.const(0), W.lset(1), W.const(0), W.lset(4),
    W.loop([
      W.lget(0), W.ttag,
      W.if([
        W.lget(0), W.ttag, W.const(1), W.bin("Eq"),
        W.if([W.lget(0), W.tchild0, W.lset(0), W.br(2)], [
          // fork(leaf, r) (a Nat's succ): the leaf is no tag, so only r is left to search
          W.lget(0), W.tchild0, W.ttag, W.const(0), W.bin("Eq"), W.if([W.lget(0), W.tchild1, W.lset(0), W.br(3)], []),
          W.block([W.lget(0), W.tchild0, W.lset(2), ...TOK_SIG.flatMap(code), ...notTag(2, 0, 0), W.tleaf, W.ret]),
          W.lget(1), W.lget(0), W.tchild1, W.store(0),
          W.lget(1), W.const(1), W.bin("Add"), W.lset(1),
          W.lget(0), W.tchild0, W.lset(0),
          W.br(2),
        ]),
      ], [
        W.lget(1), W.const(0), W.bin("Eq"), W.if([W.tleaf, W.tmkstem, W.ret], []),
        W.lget(1), W.const(1), W.bin("Sub"), W.ltee(1), W.load(0), W.lset(0),
        W.br(1),
      ]),
    ]),
  ])
}

// ---- Path B: source overlays

/// A tree winner's loop as a disp accumulator `{x, acc} => triage(ret, {_} => ret, {h, tl} =>
/// name(x', acc'), x)` (the body of `let rec name`), read off its actions on locals [x, acc]
/// (x = cons(h, tl)). Null when an action is not one this reading knows.
export function loopToDisp(fn: WFunc, name = "go"): string | null {
  const shape = peelShape(fn)
  if (!shape || fn.arity + fn.numLocals !== 2) return null
  const locals = ["cons(h, tl)", "acc"]
  const stack: string[] = []
  for (const i of shape.then) {
    if (i.op === "LGet") stack.push(locals[i.i])
    else if (i.op === "TLeaf") stack.push("t")
    else if (i.op === "TChild0" || i.op === "TChild1") {
      const v = stack.pop()
      if (v !== "cons(h, tl)") return null
      stack.push(i.op === "TChild0" ? "h" : "tl")
    } else if (i.op === "TMkFork") {
      const r = stack.pop()!, l = stack.pop()!
      stack.push(l === "t" ? `succ(${r})` : `cons(${l}, ${r})`)
    } else if (i.op === "LSet") locals[i.i] = stack.pop()!
    else if (i.op === "Br" && i.depth === 1) break
    else return null
  }
  const x = locals[0] === "cons(h, tl)" ? "x" : locals[0]
  const ret = shape.ret === 1 ? "acc" : "x"
  return `{x, acc} => triage(${ret}, {_} => ${ret}, {h, tl} => ${name}(${x}, ${locals[1]}), x)`
}

export interface OptEntry {
  /// "Nat.add", "List.len" or "List.rev"
  lib: "Nat.add" | "List.len" | "List.rev"
  /// the tree target and its verified winner (registered domain-guarded)
  target: Target
  fn: WFunc
}

/// Per library function: the loop's name and the rebind with its induction proof (the loop itself
/// comes from the winner).
const OVERLAY: Record<OptEntry["lib"], { loop: string; proof: string }> = {
  "Nat.add": { loop: "nat_add_loop", proof: `// Nat.add: the accumulator loop, by induction on a with add_succ_r
let rec pf_add_succ_r := {a, b} => if (is_zero(a)) { t } else { pf_add_succ_r(nat_pred(a), b) }
let T_add_succ_r := {a : Nat} -> {b : Nat} -> Eq(nat_add_spec_ref(a, succ(b)), succ(nat_add_spec_ref(a, b)))
let rec pf_nat_add_loop := {a, b} =>
	if (is_zero(a)) { t } else { seq(pf_nat_add_loop(nat_pred(a), succ(b)), as(T_add_succ_r, pf_add_succ_r)(nat_pred(a), b)) }
Nat.add := { new := nat_add_loop; proof := pf_nat_add_loop }` },
  // The counting loop from 0 as an accumulator does not pass the kernel's type check at
  // List.len's Implicit({A} => List(A) -> Nat): A shows only in the argument, so a call to the
  // assumed loop cannot be instantiated. Its step adds one succ per cons, so the same count is
  // the direct recursion succ(go(tl)), which the fix rule checks at that type.
  "List.len": { loop: "", proof: `// List.len: one succ per cons (the loop's step), by induction on the list
let list_len_loop : Implicit({A} => List(A) -> Nat) := fix({go, x} => triage(zero, {_} => zero, {_h, tl} => succ(go(tl)), x))
let rec pf_list_len_loop := {xs} => if (xs.is_nil) { t } else { pf_list_len_loop(xs.tail) }
List.len := { new := list_len_loop; proof := pf_list_len_loop }` },
  "List.rev": { loop: "rev_loop", proof: `// List.rev: the cons-onto loop from [], by induction with append's associativity
let app_spec_ref := List.append
let rec pf_rev_app_nil := {xs} => if (xs.is_nil) { t } else { pf_rev_app_nil(xs.tail) }
let T_rev_app_nil := {xs : List(Tree)} -> Eq(app_spec_ref(xs, []), xs)
let rec pf_rev_app_assoc := {xs, ys, zs} => if (xs.is_nil) { t } else { pf_rev_app_assoc(xs.tail, ys, zs) }
let T_rev_app_assoc := {xs : List(Tree)} -> {ys : List(Tree)} -> {zs : List(Tree)} -> Eq(app_spec_ref(app_spec_ref(xs, ys), zs), app_spec_ref(xs, app_spec_ref(ys, zs)))
let rec pf_rev_loop := {xs, acc} =>
	if (xs.is_nil) { t } else { seq(pf_rev_loop(xs.tail, cons(xs.head, acc)), as(T_rev_app_assoc, pf_rev_app_assoc)(rev_spec_ref(xs.tail), [xs.head], acc)) }
let T_rev_loop := {xs : List(Tree)} -> {acc : List(Tree)} -> Eq(rev_loop(xs, acc), app_spec_ref(rev_spec_ref(xs), acc))
let list_rev_loop : Implicit({A} => List(A) -> List(A)) := {xs} => rev_loop(xs, [])
List.rev := { new := list_rev_loop; proof := {xs} => seq(as(T_rev_loop, pf_rev_loop)(xs, []), as(T_rev_app_nil, pf_rev_app_nil)(rev_spec_ref(xs))) }` },
}

const rel = (from: string, libPath: string) => {
  const r = relative(dirname(from), join(REPO, "lib", libPath))
  return r.startsWith(".") ? r : `./${r}`
}

/// A .opt.disp overlay for lib/nat.disp and lib/list.disp at `outPath`: the entries' loops
/// rebound through their guards, and `wasm_morphism_manifest`: pair(name, pair(definition,
/// pair(program, arity))) per entry, before and after the rebind, the program domain-guarded.
export function emitLibOptDisp(entries: OptEntry[], outPath: string): string {
  const lines = [
    `// Generated by evaluators/wasm-eval/flywheel/apply.ts (emitLibOptDisp): verified overlay for`,
    `// lib/nat.disp and lib/list.disp from synthesized Wasm-0 tree loops. Each rebind's guard checks`,
    `// its proof that the loop equals the spec with the disp kernel; the manifest carries the winners for`,
    `// registerWasmMorphism (applyOptManifest).`,
    `open use "${rel(outPath, "kernel/prelude.disp")}"`,
    `open use "${rel(outPath, "nat.disp")}"`,
    `open use "${rel(outPath, "list.disp")}"`,
    `open use raw "${rel(outPath, "wasm/u64.disp")}"`,
    `open use raw "${rel(outPath, "wasm/isa.disp")}"`,
    ``,
    `// the specs, captured before any rebind`,
    `let nat_add_spec_ref := Nat.add`,
    `let len_spec_ref := List.len`,
    `let rev_spec_ref := List.rev`,
  ]
  // the loops, read off the winners
  lines.push(``, `// the winners' loops`)
  for (const e of entries) {
    const o = OVERLAY[e.lib]
    const loop = loopToDisp(e.fn, o.loop || "loop")
    if (!loop) throw new Error(`emitLibOptDisp: cannot read ${formatWFunc(e.fn)} as an accumulator`)
    if (e.lib === "List.len") {
      if (!loop.includes("(tl, succ(acc))") || !loop.startsWith("{x, acc} => triage(acc,")) throw new Error(`emitLibOptDisp: ${formatWFunc(e.fn)} does not count conses`)
      continue
    }
    lines.push(`// ${e.target.name}: ${formatWFunc(e.fn)}`, `let rec ${o.loop} := ${loop}`)
  }
  const manifest: string[] = []
  for (const e of entries) {
    const guarded = guardTreeDomain(e.fn, e.target.domain === "nat" ? "nat" : "list")
    const id = e.lib.replace(".", "_").toLowerCase()
    lines.push(``, OVERLAY[e.lib].proof)
    lines.push(`let wasm_${id} := ${dispSource(guarded)}`)
    manifest.push(`pair("${e.lib}", pair(${e.lib}, pair(wasm_${id}, ${e.fn.arity})))`, `pair("${e.lib} (spec)", pair(${spec(e.lib)}, pair(wasm_${id}, ${e.fn.arity})))`)
  }
  lines.push(``, `// the winners (domain-guarded), for registerWasmMorphism: after the rebind and the spec itself`,
    `wasm_morphism_manifest := [\n\t${manifest.join(",\n\t")}\n]`, ``)
  const text = lines.join("\n")
  mkdirSync(dirname(outPath), { recursive: true })
  writeFileSync(outPath, text)
  return text
}
const spec = (lib: OptEntry["lib"]) => lib === "Nat.add" ? "nat_add_spec_ref" : lib === "List.len" ? "len_spec_ref" : "rev_spec_ref"

/// Register every entry of a loaded `wasm_morphism_manifest` (its handle).
export function applyOptManifest(session: WasmEvalSession, manifest: number): ApplyReport {
  const s = session
  const out: ApplyReport = { registered: [], skipped: [] }
  const fork = (h: number) => {
    const c = s.classify!(h)
    if (c.tag !== "fork") throw new Error("applyOptManifest: not a manifest")
    return [c.left, c.right] as const
  }
  const str = (h: number) => {
    let r = ""
    for (let c = s.classify!(h); c.tag === "fork"; c = s.classify!(c.right)) {
      let n = 0
      for (let d = s.classify!(c.left); d.tag === "fork"; d = s.classify!(d.right)) n++
      r += String.fromCodePoint(n)
    }
    return r
  }
  const nat = (h: number) => { let n = 0; for (let c = s.classify!(h); c.tag === "fork"; c = s.classify!(c.right)) n++; return n }
  for (let c = s.classify!(manifest); c.tag === "fork"; c = s.classify!(c.right)) {
    const [name, rest] = fork(c.left)
    const [def, rest2] = fork(rest)
    const [prog, arity] = fork(rest2)
    const label = str(name)
    if (s.registerWasmMorphism(def, prog, nat(arity))) out.registered.push(label)
    else out.skipped.push({ name: label, why: "not a program of that arity" })
  }
  return out
}

/// A word winner's proofs.disp kernel check, as disp source (null when its target has none).
export function u64CertSource(t: Target, fn: WFunc, prog: string): string | null {
  const k = t.kernel, n = maxPathOps(fn.body)
  if (!k || n === null) return null
  return k.via === "if"
    ? `certify_wasm_bin_if("${k.ctag}", "${k.otag}", ${n}, ${prog}, ${k.spec})`
    : `certify_wasm_prim("${k.otag}", ${n}, ${prog}, ${k.spec})`
}

/// A .disp file at `outPath` holding the word winners and their kernel checks: `cert_ok_<name>`
/// is true when the kernel answered `yes`, and a `test` says so.
export function emitU64CertDisp(entries: { target: Target; fn: WFunc }[], outPath: string): string {
  const lines = [
    `// Generated by evaluators/wasm-eval/flywheel/apply.ts (emitU64CertDisp): synthesized Wasm-0`,
    `// winners and lib/wasm/proofs.disp's kernel theorem about each (any primitives in their place):`,
    `// each check answers \`yes\` or the kernel's reason, and Wasm.proof_ok reads that as a Bool.`,
    `open use "${rel(outPath, "kernel/prelude.disp")}"`,
    `open use raw "${rel(outPath, "wasm/u64.disp")}"`,
    `open use raw "${rel(outPath, "wasm/isa.disp")}"`,
    `open use raw "${rel(outPath, "wasm/eval.disp")}"`,
    `open use "${rel(outPath, "wasm/proofs.disp")}"`,
  ]
  for (const { target, fn } of entries) {
    const name = `flywheel_${target.name}`
    const cert = u64CertSource(target, fn, name)
    if (!cert) continue
    lines.push(``, `// ${formatWFunc(fn)}`, `${name} := ${dispSource(fn)}`, `cert_ok_${target.name} := Wasm.proof_ok(${cert})`, `test cert_ok_${target.name} = true`)
  }
  const text = lines.join("\n") + "\n"
  mkdirSync(dirname(outPath), { recursive: true })
  writeFileSync(outPath, text)
  return text
}

/// Record a verified Tier-2 Wasm-0/1 winner directly into a content-addressed `RefinementStore`,
/// measuring `.wasm` byte size via `wasmEmitBytes` and keying by the spec handle's Merkle SHA-256.
export function recordWinnerToStore(
  store: RefinementStore,
  session: WasmEvalSession,
  opts: {
    specName: string
    specHandle: number
    code: WFunc | WModule
    arity: number
    proof: ProofReceipt
    metrics?: ViewMetrics
    cacheWasmBytes?: boolean
  },
): StoredView {
  const specHash = hashTreeHandle(session, opts.specHandle)
  const progHandle = isWModule(opts.code)
    ? buildWModule(session, opts.code)
    : buildWFunc(session, opts.code)
  const bytes = session.wasmEmitBytes(progHandle)
  const metrics: ViewMetrics = {
    ...(opts.metrics ?? {}),
    instrCount: opts.metrics?.instrCount ?? (isWModule(opts.code)
      ? opts.code.fns.reduce((n, f) => n + instrCount(f), 0)
      : instrCount(opts.code)),
    ...(bytes ? { wasmBytes: bytes.length } : {}),
  }
  return store.put({
    specName: opts.specName,
    specHash,
    tier: 2,
    target: "wasm-0",
    arity: opts.arity,
    code: opts.code,
    proof: {
      ...opts.proof,
      verifiedByKernelHash: opts.proof.verifiedByKernelHash ?? store.kernelHash,
    },
    metrics,
    ...(opts.cacheWasmBytes && bytes ? { wasmBytesB64: Buffer.from(bytes).toString("base64") } : {}),
  })
}
