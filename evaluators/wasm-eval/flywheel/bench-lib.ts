// Real lib/ before and after, on wasm-eval.
//
// Benchmark A, run time: Nat.add, Nat.dbl, Nat.saturating_sub (lib/nat.disp), List.len, List.rev
// (lib/list.disp) and has_tag_spec("EvalHandle", v) (lib/wasm/morphism.disp) on fresh inputs,
// memo cleared before every call, three ways: the spec as written; the existing hand-written
// overlays (lib/nat.opt.disp, lib/list.opt.disp; has_tag_spec has none); the spec with the
// verified Wasm winners registered as morphisms (Cranelift-compiled, domain-guarded, and
// wtHasTagEvalHandle on has_tag_spec("EvalHandle")). Steps are the eager reducer's dispatches;
// a morphism hit spends none.
//
// Benchmark B, checking time (C_ver): the disp kernel's own work, on cold sessions, without and
// with morphisms (the tree winners on Nat.add / Nat.dbl / Nat.saturating_sub / List.len /
// List.rev; the kernel no longer scans for a tag, so has_tag_spec is not among them): four
// lib/wasm/proofs.disp checks, and elaborating lib/nat.opt.disp (its guards run the kernel).
// Each verdict must come out the same tree both ways.
//
//   tsx evaluators/wasm-eval/flywheel/bench-lib.ts [--json]

import { resolve, dirname, join } from "node:path"
import { fileURLToPath } from "node:url"
import { createHash } from "node:crypto"
import { setFlagsFromString } from "node:v8"
import { runInNewContext } from "node:vm"
import { parseProgram } from "../../../src/compile.js"
import { verifiedModules } from "../../../src/elab/state.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { J, treeBuilder, type JsTree, type TreeBuilder, type WFunc } from "./ast.js"
import { applyMorphisms, guardTreeDomain, wtHasTagEvalHandle, type MorphismBinding } from "./apply.js"
import { consHead, isForkAt, peelLoop, stepSucc, stepTail } from "./proposer.js"
import { W } from "./ast.js"

/// A session's native memory goes only when V8 collects its wrapper (dispose drops the reference),
/// and a small JS heap seldom triggers that; its N-API finalizer then runs on a later turn of the
/// event loop. Free one now: drop it, collect, and yield until the finalizer has run.
let gcFn: (() => void) | undefined
export async function freeSession(s: { dispose(): void }): Promise<void> {
  s.dispose()
  if (!gcFn) { setFlagsFromString("--expose-gc"); gcFn = runInNewContext("gc") as () => void }
  for (let i = 0; i < 3; i++) { gcFn(); await new Promise(r => setImmediate(r)) }
}

const REPO = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..")
const HOST = resolve(REPO, "lib/wasm/_bench_lib_host.disp")

/// The tree winners the flywheel finds (verifier.ts's tree targets), as the benchmark registers them.
export const TREE_WINNERS: Record<string, WFunc> = {
  wt_nat_add: peelLoop(2, isForkAt(0), [stepTail(0), stepSucc(1)], 1),
  wt_nat_dbl: peelLoop(1, isForkAt(0), [stepTail(0), stepSucc(1), stepSucc(1)], 1),
  wt_nat_sat_sub: peelLoop(2, [...isForkAt(0), ...isForkAt(1), W.bin("And")], [stepTail(0), stepTail(1)], 0),
  wt_list_len: peelLoop(1, isForkAt(0), [stepTail(0), stepSucc(1)], 1),
  wt_list_rev: peelLoop(1, isForkAt(0), [consHead(0, 1), stepTail(0)], 1),
}

const LIB_NAMES = `nat_add := Nat.add
nat_dbl := Nat.dbl
nat_sat_sub := Nat.saturating_sub
list_len := List.len
list_rev := List.rev
`
/// has_tag_spec with the test tag, as Benchmark A and the morphism see it
const HAS_TAG_HOST = `open use "../kernel/prelude.disp"\nopen use raw "morphism.disp" {}\nhas_tag_eh := has_tag_spec("EvalHandle")\n`
type Defs = Map<string, number>
function load(s: WasmEvalSession, src: string, path = HOST): Defs {
  const decls = parseProgram(src, path, { session: s as never }) as unknown as { kind: string; name: string; tree: number }[]
  return new Map(decls.filter(d => d.kind === "Def").map(d => [d.name, d.tree]))
}

/// The bindings Benchmark A and B register: each tree winner domain-guarded on its lib
/// definition, and wtHasTagEvalHandle on has_tag_spec("EvalHandle") where the host defines it.
export function libBindings(defs: Defs, winners: Record<string, WFunc> = TREE_WINNERS, which = ["has_tag", "Nat.add", "Nat.dbl", "Nat.saturating_sub", "List.len", "List.rev"]): MorphismBinding[] {
  const all: MorphismBinding[] = [
    { name: "has_tag", spec: defs.get("has_tag_eh")!, prog: wtHasTagEvalHandle(), arity: 1 },
    { name: "Nat.add", spec: defs.get("nat_add")!, prog: guardTreeDomain(winners.wt_nat_add, "nat"), arity: 2 },
    { name: "Nat.dbl", spec: defs.get("nat_dbl")!, prog: guardTreeDomain(winners.wt_nat_dbl, "nat"), arity: 1 },
    { name: "Nat.saturating_sub", spec: defs.get("nat_sat_sub")!, prog: guardTreeDomain(winners.wt_nat_sat_sub, "nat"), arity: 2 },
    { name: "List.len", spec: defs.get("list_len")!, prog: guardTreeDomain(winners.wt_list_len, "list"), arity: 1 },
    { name: "List.rev", spec: defs.get("list_rev")!, prog: guardTreeDomain(winners.wt_list_rev, "list"), arity: 1 },
  ]
  return all.filter(b => which.includes(b.name) && b.spec !== undefined)
}

// ---- Kernel-like trees for has_tag_spec

function rng(seed: number) {
  let s = seed >>> 0
  return () => ((s = (s * 1664525 + 1013904223) >>> 0) / 2 ** 32)
}
/// A list of kernel-shaped items (string-tagged pairs, small Nats, stems, pairs) with about
/// `nodes` distinct nodes; with `tok`, an item 80% of the way along is pair("EvalHandle", pair("U", 7)).
export function kernelLikeTree(nodes: number, tok: boolean, seed = 7): JsTree {
  const r = rng(seed)
  const tags = ["Done", "Pair", "App", "Lam", "Var", "Fault", "C", "Next", "Step", "Arg"]
  const item = (depth: number): JsTree => {
    const k = r()
    if (depth > 10 || k < 0.2) return J.nat(Math.floor(r() * 40))
    if (k < 0.3) return J.stem(item(depth + 1))
    if (k < 0.7) return J.fork(J.str(tags[Math.floor(r() * tags.length)]), item(depth + 1))
    return J.fork(item(depth + 1), item(depth + 1))
  }
  const items: JsTree[] = []
  while (jsDistinct(J.list(items)) < nodes) items.push(item(0))
  if (tok) items[Math.floor(items.length * 0.8)] = J.fork(J.str("EvalHandle"), J.fork(J.str("U"), J.nat(7)))
  return J.list(items)
}
/// Distinct nodes of a JsTree (what the hash-consed arena holds).
export function jsDistinct(x: JsTree): number {
  const seen = new Set<number>()
  const stack = [x]
  while (stack.length) {
    const t = stack.pop()!
    if (seen.has(t.id)) continue
    seen.add(t.id)
    if (t.a) stack.push(t.a)
    if (t.b) stack.push(t.b)
  }
  return seen.size
}
/// Nodes of a JsTree as a tree (shared subtrees counted each time they occur).
export function jsSize(x: JsTree): number {
  const memo = new Map<number, number>()
  const go = (t: JsTree): number => {
    let n = memo.get(t.id)
    if (n === undefined) memo.set(t.id, (n = 1 + (t.a ? go(t.a) : 0) + (t.b ? go(t.b) : 0)))
    return n
  }
  return go(x)
}

// ---- Benchmark A

export interface RunRow { mode: "spec" | "opt" | "morphism"; steps: number; ms: number; hits: number; fallbacks: number; answer: string }
export interface BenchARow { name: string; input: string; spec: RunRow; opt: RunRow | null; morphism: RunRow; agree: boolean; speedupVsSpec: number; speedupVsOpt: number | null }

const hash = (s: string) => createHash("sha256").update(s).digest("hex").slice(0, 16)
const clear = (s: WasmEvalSession) => (s as unknown as { clearCaches(): void }).clearCaches()

/// A call on rep k's inputs. An application node keeps its answer after clearCaches, so rep k
/// gets inputs no earlier call has seen: the second argument of Nat.add moves, the difference of
/// Nat.saturating_sub's, a list's last item. (A Nat's predecessors are shared, so a 1-argument
/// recursion like the overlay's Nat.dbl still meets earlier answers: the report times the first
/// call only, and the later reps check that the morphism answers every time.)
interface ACase { name: string; def: string; input: string; args: (b: TreeBuilder, k: number) => number[] }
const listEnding = (b: TreeBuilder, n: number, k: number) => b.list(Array.from({ length: n }, (_, i) => b.nat(i === n - 1 ? 100 + k : i % 5)))
export const A_CASES: ACase[] = [
  { name: "Nat.add", def: "nat_add", input: "(2000, 3000)", args: (b, k) => [b.nat(2000), b.nat(3000 + k)] },
  { name: "Nat.dbl", def: "nat_dbl", input: "(2000)", args: (b, k) => [b.nat(2000 + k)] },
  { name: "Nat.saturating_sub", def: "nat_sat_sub", input: "(2500, 1000)", args: (b, k) => [b.nat(2500 + 2 * k), b.nat(1000 + k)] },
  { name: "List.len", def: "list_len", input: "(1000 items)", args: (b, k) => [listEnding(b, 1000, k)] },
  { name: "List.rev", def: "list_rev", input: "(400 items)", args: (b, k) => [listEnding(b, 400, k)] },
]

function timeCall(s: WasmEvalSession, f: number, args: (k: number) => number[], reps: number) {
  const runs: { steps: number; ms: number; out: number }[] = []
  for (let k = 0; k < reps; k++) {
    const a = args(k)
    clear(s)
    const st0 = s.stats!().steps
    const t0 = performance.now()
    const out = a.reduce((acc, x) => s.apply(acc, x), f)
    runs.push({ ms: performance.now() - t0, steps: s.stats!().steps - st0, out })
  }
  return runs[0]
}

const libHost = (mode: RunRow["mode"]) => mode === "opt"
  ? `open use "../kernel/prelude.disp"\nopen use "../nat.opt.disp"\nopen use "../list.opt.disp"\n${LIB_NAMES}`
  : `open use "../kernel/prelude.disp"\nopen use "../nat.disp"\nopen use "../list.disp"\n${LIB_NAMES}`

export async function benchA(opts: { reps?: number; tokNodes?: number[] } = {}): Promise<BenchARow[]> {
  const reps = opts.reps ?? 5
  const make = (mode: RunRow["mode"], src: string, which?: string[]) => {
    const s = wasmEvalBackend.createSession()
    const defs = load(s, src)
    if (mode === "morphism") {
      const r = applyMorphisms(s, libBindings(defs, TREE_WINNERS, which))
      if (r.skipped.length) throw new Error(`benchA: not registered: ${JSON.stringify(r.skipped)}`)
    }
    return { s, defs, b: treeBuilder(s), mode }
  }
  const measure = (x: ReturnType<typeof make>, def: string, args: (b: TreeBuilder, k: number) => number[]): RunRow => {
    const c0 = x.s.wasmCounters()
    const r = timeCall(x.s, x.defs.get(def)!, k => args(x.b, k), reps)
    const c1 = x.s.wasmCounters()
    return { mode: x.mode, steps: r.steps, ms: r.ms, hits: (c1.morphismHits - c0.morphismHits) / reps, fallbacks: (c1.morphismFallbacks - c0.morphismFallbacks) / reps, answer: hash(x.s.dumpTernary(r.out)) }
  }
  const row = (name: string, input: string, spec: RunRow, opt: RunRow | null, morphism: RunRow): BenchARow => ({
    name, input, spec, opt, morphism,
    agree: spec.answer === morphism.answer && (!opt || opt.answer === spec.answer),
    speedupVsSpec: spec.ms / morphism.ms, speedupVsOpt: opt ? opt.ms / morphism.ms : null,
  })
  const sessions = (["spec", "opt", "morphism"] as const).map(m => make(m, libHost(m)))
  const rows: BenchARow[] = []
  for (const c of A_CASES) {
    const [spec, opt, morphism] = sessions.map(x => measure(x, c.def, c.args))
    rows.push(row(c.name, c.input, spec, opt, morphism))
  }
  for (const x of sessions) await freeSession(x.s)
  // has_tag_spec: a fresh session per input (its sub-calls on shared strings would otherwise be
  // answered from earlier ones); it has no overlay
  for (const n of opts.tokNodes ?? [500, 2000]) for (const tok of [false, true]) {
    const tree = kernelLikeTree(n, tok, n * 31)
    const one = async (mode: RunRow["mode"]) => {
      const x = make(mode, HAS_TAG_HOST, ["has_tag"])
      const r = measure(x, "has_tag_eh", b => [b.fromJs(tree)])
      await freeSession(x.s)
      return r
    }
    rows.push(row(`has_tag_spec("EvalHandle")`, `(${jsDistinct(tree)} distinct / ${jsSize(tree)} tree nodes, tag ${tok ? "present" : "absent"})`, await one("spec"), null, await one("morphism")))
  }
  return rows
}

// ---- Benchmark B

export interface BenchBRow { check: string; without: { steps: number; ms: number; ok: boolean; verdict: string }; with: { steps: number; ms: number; ok: boolean; verdict: string; hits: number; fallbacks: number }; same: boolean; speedup: number }

const CERT_HOST = `open use "../kernel/prelude.disp"
open use "../nat.disp"
open use "../list.disp"
open use raw "u64.disp"
open use raw "isa.disp"
open use raw "eval.disp"
open use "morphism.disp"
open use "proofs.disp"
cert_ok := Wasm.proof_ok
c_wasm_sat_sub := {go} => mk_cert_wasm_sat_sub(go)
c_wasm_min := {go} => mk_cert_wasm_min(go)
c_add_acc := {go} => mk_cert_add_acc(go)
c_len_acc := {go} => mk_cert_len_acc(go)
${LIB_NAMES}`
export const B_CERTS = ["c_wasm_sat_sub", "c_wasm_min", "c_add_acc", "c_len_acc"]

/// Benchmark B on fresh sessions: each check without and with the morphisms registered.
export async function benchB(opts: { certs?: string[]; overlays?: string[]; which?: string[] } = {}): Promise<BenchBRow[]> {
  const rows: BenchBRow[] = []
  const certs = opts.certs ?? B_CERTS
  const run = async (withM: boolean) => {
    const s = wasmEvalBackend.createSession()
    const defs = load(s, CERT_HOST)
    if (withM) applyMorphisms(s, libBindings(defs, TREE_WINNERS, opts.which))
    const out = new Map<string, { steps: number; ms: number; ok: boolean; verdict: string; hits: number; fallbacks: number }>()
    for (const c of certs) {
      clear(s)
      const c0 = s.wasmCounters(), st0 = s.stats!().steps
      const t0 = performance.now()
      // why_at's answer: yes, or the kernel's reason
      const cert = s.apply(defs.get(c)!, s.leaf())
      const ok = s.equal!(s.apply(defs.get("cert_ok")!, cert), s.leaf())
      const ms = performance.now() - t0
      const c1 = s.wasmCounters()
      out.set(c, { steps: s.stats!().steps - st0, ms, ok, verdict: hash(s.dumpTernary(cert)), hits: c1.morphismHits - c0.morphismHits, fallbacks: c1.morphismFallbacks - c0.morphismFallbacks })
    }
    await freeSession(s)
    return out
  }
  const a = await run(false), b = await run(true)
  for (const c of certs) {
    const x = a.get(c)!, y = b.get(c)!
    rows.push({ check: `proofs.disp ${c.replace(/^c_/, "mk_cert_")}`, without: x, with: y, same: x.verdict === y.verdict && x.ok === y.ok, speedup: x.ms / y.ms })
  }
  for (const overlay of opts.overlays ?? ["nat.opt.disp"]) {
    const abs = resolve(REPO, "lib", overlay)
    const elab = async (withM: boolean) => {
      const s = wasmEvalBackend.createSession()
      const defs = load(s, `open use "../kernel/prelude.disp"\nopen use "../nat.disp"\nopen use "../list.disp"\n${LIB_NAMES}`)
      if (withM) applyMorphisms(s, libBindings(defs, TREE_WINNERS, opts.which))
      verifiedModules.delete(abs)
      clear(s)
      const c0 = s.wasmCounters(), st0 = s.stats!().steps
      const t0 = performance.now()
      let ok = true, verdict = "accepted"
      try { load(s, `open use "../${overlay}"\nx := t\n`, resolve(REPO, "lib/wasm/_bench_overlay_host.disp")) } catch (e) { ok = false; verdict = String(e).slice(0, 200) }
      const ms = performance.now() - t0
      const c1 = s.wasmCounters()
      const r = { steps: s.stats!().steps - st0, ms, ok, verdict, hits: c1.morphismHits - c0.morphismHits, fallbacks: c1.morphismFallbacks - c0.morphismFallbacks }
      await freeSession(s)
      return r
    }
    const x = await elab(false), y = await elab(true)
    rows.push({ check: `elaborate lib/${overlay} (its guards)`, without: x, with: y, same: x.ok === y.ok && x.verdict === y.verdict, speedup: x.ms / y.ms })
  }
  return rows
}

// ---- Report

const f = (x: number) => (x < 10 ? x.toFixed(2) : x < 1000 ? x.toFixed(1) : x.toFixed(0))
const table = (head: string[], rows: (string | number)[][]) =>
  [`| ${head.join(" | ")} |`, `|${head.map(() => "---").join("|")}|`, ...rows.map(r => `| ${r.join(" | ")} |`)].join("\n")

export function reportA(rows: BenchARow[]): string {
  return table(["call", "input", "spec steps / ms", ".opt.disp steps / ms", "morphism steps / ms", "hits", "same answer", "× vs spec", "× vs .opt.disp"],
    rows.map(r => [r.name, r.input, `${r.spec.steps} / ${f(r.spec.ms)}`, r.opt ? `${r.opt.steps} / ${f(r.opt.ms)}` : "— (none)", `${r.morphism.steps} / ${f(r.morphism.ms)}`, r.morphism.hits, r.agree ? "yes" : "NO", `${f(r.speedupVsSpec)}×`, r.speedupVsOpt === null ? "—" : `${f(r.speedupVsOpt)}×`]))
}
export function reportB(rows: BenchBRow[]): string {
  return table(["kernel check", "without: steps / ms", "with: steps / ms", "hits / fallbacks", "verdict", "same verdict", "speedup"],
    rows.map(r => [r.check, `${r.without.steps} / ${f(r.without.ms)}`, `${r.with.steps} / ${f(r.with.ms)}`, `${r.with.hits} / ${r.with.fallbacks}`, r.without.ok ? "accepted" : "rejected", r.same ? "yes" : "NO", `${f(r.speedup)}×`]))
}

if (process.argv[1] && import.meta.url.endsWith(process.argv[1].split("/").pop()!)) {
  if (!wasmEvalAvailable()) {
    console.error("wasm-eval artifact missing (run evaluators/wasm-eval/build-native.sh)")
    process.exit(1)
  }
  const a = await benchA(), b = await benchB()
  if (process.argv.includes("--json")) console.log(JSON.stringify({ a, b }, null, 2))
  else console.log(`## Benchmark A: lib/ at run time\n\n${reportA(a)}\n\n## Benchmark B: kernel checking time\n\n${reportB(b)}`)
}
