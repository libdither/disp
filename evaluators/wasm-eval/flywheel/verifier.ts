// The flywheel's pipeline on one wasm-eval session:
//   1. propose (C_prop)        — a proposer.ts generator
//   2. refute fast (C_fast)    — 3 quick probes on wasm-eval's native graded `wasm_exec`, then the
//                                edge + random probes through `wasmMeasure` / `wasmMeasureTree`
//                                (graded beside Cranelift, which must agree), against the disp spec
//   3. verify (C_ver)          — the disp kernel on lib/wasm/proofs.disp's theorems about the
//                                candidate itself, and always a bounded exhaustive grid on graded
//                                `wasm_exec` plus V8 running the emitted .wasm (tree programs with
//                                the session's trees behind the env.t_* imports). certKind says
//                                what was proved:
//                                  "kernel-certified": the kernel accepted the whole input → output
//                                    theorem (word programs without loops: certify_wasm_prim,
//                                    certify_wasm_bin_if, for any primitives in the program's place;
//                                    each answers why_at's `yes` or the kernel's reason);
//                                  "kernel-step-and-inductive": tree loops — the kernel accepted one
//                                    pass of the candidate's own loop body (step and exit) and the
//                                    induction that the accumulator it builds is the spec; chaining
//                                    the passes is the unchecked step (proofs.disp says why);
//                                  "bounded-exhaustive": only the grid.
//   4. calibrate (ΔT)          — spec time on the eager reducer vs Cranelift and V8 per call
// and the Q3 numbers: E_search = (C_prop + C_fast + (p + (1 - p) q) C_ver) / p, per candidate
// costs; ΔT = spec - jit; break-even calls N = ceil(E_search / ΔT).

import { resolve, dirname, join } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../../../src/compile.js"
import { wasmEvalBackend, type WasmEvalSession, type WasmStatus } from "../../../src/eval/wasm-eval.js"
import { J, U64_MAX, W, instrCount, readU64, treeBuilder, type BinOp, type JsTree, type TreeBuilder, type WFunc, type WInstr } from "./ast.js"
import type { Candidate } from "./proposer.js"

const M = U64_MAX
const REPO = join(dirname(fileURLToPath(import.meta.url)), "..", "..", "..")

// ---- Targets

/// The kernel theorem for a word program without loops (lib/wasm/proofs.disp): `prim` is
/// certify_wasm_prim (the program's one primitive `otag` is any f), `if` is certify_wasm_bin_if
/// (its comparison `ctag` any predicate p as well). `spec` is a disp function of those
/// primitives and the arguments answering pair(status, answer).
export type WordKernel = { via: "prim"; otag: BinOp; spec: string } | { via: "if"; ctag: BinOp; otag: BinOp; spec: string }
/// The kernel lemmas for a tree peel loop on two locals [x, acc]: one pass of the candidate's loop
/// body takes [cons(h, tl), acc] to `post(h, tl, acc)` (a disp function) and Br 0; on [t, acc] it
/// leaves the loop; the program answers local `ret`; `acc` names the induction (proofs.disp's
/// mk_cert_*_acc, plus `bridge` when its spec is core's length / reverse and the target's List.*).
export interface LoopKernel { post: string; ret: number; acc: "add" | "len" | "rev"; bridge?: "len" | "rev" }

export interface Target {
  name: string
  arity: number
  /// "u64" (default): words in, a word out; "tree": a WTFunc on Nat or list trees
  kind?: "u64" | "tree"
  /// the spec as a disp function: over U64 words (lib/wasm/u64.disp), or for tree targets the
  /// library function itself (Nat.add, List.len, ...)
  spec: string
  /// the spec answers Option(U64), and None means the program must trap
  checked?: boolean
  kernel?: WordKernel
  loop?: LoopKernel
  /// "u64": every word; "small": arguments small enough for an O(n) spec (n <= 255 here);
  /// "nat" / "list": Nat or list trees
  domain: "u64" | "small" | "nat" | "list"
  fuel: number
  /// checks past the disp spec's reach, for programs without loops: (args, value) from math
  edgeRef?: { args: bigint[]; value: bigint }[]
}

const gauss = (n: bigint) => (n * (n + 1n)) / 2n
const prim = (otag: BinOp, args: "ab" | "aa"): WordKernel => ({ via: "prim", otag, spec: args === "ab" ? `{f, a, b} => pair("Done", f(a, b))` : `{f, a, _b} => pair("Done", f(a, a))` })
export const TARGETS: Record<string, Target> = {
  add_u64: { name: "add_u64", arity: 2, spec: "{a, b} => U64.add(a, b)", kernel: prim("Add", "ab"), domain: "u64", fuel: 1000 },
  dbl_u64: { name: "dbl_u64", arity: 1, spec: "{a} => U64.add(a, a)", kernel: prim("Add", "aa"), domain: "u64", fuel: 1000 },
  sat_sub_u64: {
    name: "sat_sub_u64", arity: 2, domain: "u64", fuel: 1000,
    spec: "{a, b} => if (U64.lt_u(a, b)) { U64.zero } else { U64.sub(a, b) }",
    kernel: { via: "if", ctag: "LtU", otag: "Sub", spec: `{lt, sub, a, b} => pair("Done", if (lt(a, b)) { U64.zero } else { sub(a, b) })` },
  },
  sum_to_n: {
    name: "sum_to_n", arity: 1, domain: "small", fuel: 10_000,
    spec: "fix({go, n} => if (U64.is_zero(n)) { U64.zero } else { U64.add(n, go(U64.sub(n, U64.one))) })",
    // the largest n with n (n + 1) < 2^64, where the closed form stops being exact
    edgeRef: [4294967295n, 3037000499n, 65536n].map(n => ({ args: [n], value: gauss(n) })),
  },
  sub_u64: { name: "sub_u64", arity: 2, spec: "{a, b} => U64.sub(a, b)", kernel: prim("Sub", "ab"), domain: "u64", fuel: 1000 },
  mul_u64: { name: "mul_u64", arity: 2, spec: "{a, b} => U64.mul(a, b)", kernel: prim("Mul", "ab"), domain: "u64", fuel: 1000 },
  min_u64: {
    name: "min_u64", arity: 2, spec: "{a, b} => if (U64.lt_u(a, b)) { a } else { b }", domain: "u64", fuel: 1000,
    kernel: { via: "if", ctag: "LtU", otag: "Sub", spec: `{lt, _f, a, b} => pair("Done", if (lt(a, b)) { a } else { b })` },
  },
  max_u64: {
    name: "max_u64", arity: 2, spec: "{a, b} => if (U64.lt_u(a, b)) { b } else { a }", domain: "u64", fuel: 1000,
    kernel: { via: "if", ctag: "LtU", otag: "Sub", spec: `{lt, _f, a, b} => pair("Done", if (lt(a, b)) { b } else { a })` },
  },
  add_checked: {
    name: "add_checked", arity: 2, checked: true, domain: "u64", fuel: 1000,
    spec: "{a, b} => { let r := U64.add_carry(a, b)\n if (r.snd) { None } else { Some(r.fst) } }",
    // traps exactly when the sum is below a (the overflow test), else answers the sum
    kernel: { via: "if", ctag: "LtU", otag: "Add", spec: `{lt, add, a, b} => if (lt(add(a, b), a)) { pair("Trap", U64.zero) } else { pair("Done", add(a, b)) }` },
  },
  // ---- tree targets: WTFuncs against lib/nat.disp and lib/list.disp
  wt_nat_add: { name: "wt_nat_add", kind: "tree", arity: 2, spec: "Nat.add", domain: "nat", fuel: 20_000, loop: { post: "{_h, tl, b} => [tl, succ(b)]", ret: 1, acc: "add" } },
  wt_nat_dbl: { name: "wt_nat_dbl", kind: "tree", arity: 1, spec: "Nat.dbl", domain: "nat", fuel: 20_000 },
  wt_nat_sat_sub: { name: "wt_nat_sat_sub", kind: "tree", arity: 2, spec: "Nat.saturating_sub", domain: "nat", fuel: 20_000 },
  wt_list_len: { name: "wt_list_len", kind: "tree", arity: 1, spec: "List.len", domain: "list", fuel: 20_000, loop: { post: "{_h, tl, n} => [tl, succ(n)]", ret: 1, acc: "len", bridge: "len" } },
  wt_list_rev: { name: "wt_list_rev", kind: "tree", arity: 1, spec: "List.rev", domain: "list", fuel: 20_000, loop: { post: "{h, tl, acc} => [tl, cons(h, acc)]", ret: 1, acc: "rev", bridge: "rev" } },
}
export const WORD_TARGETS = Object.values(TARGETS).filter(t => t.kind !== "tree")
export const TREE_TARGETS = Object.values(TARGETS).filter(t => t.kind === "tree")
export const TREE_TRAIN = ["wt_nat_add", "wt_list_rev"]
export const TREE_HELD_OUT = ["wt_list_len", "wt_nat_dbl", "wt_nat_sat_sub"]
export const TRAIN = ["add_u64", "dbl_u64", "sat_sub_u64", "sum_to_n"]
/// the winners library compression learns from
export const LIBRARY_TRAIN = ["add_u64", "dbl_u64", "sat_sub_u64"]
export const HELD_OUT = ["sub_u64", "mul_u64", "min_u64", "max_u64"]

function rng(seed: bigint) {
  let s = seed
  return () => {
    s = (s * 6364136223846793005n + 1442695040888963407n) & M
    return s >> BigInt(Number(s & 3n) * 16)
  }
}
const uniq = (xs: bigint[][]) => [...new Map(xs.map(x => [x.join(","), x])).values()]
const EDGES = [0n, 1n, 2n, 3n, 1n << 32n, 1n << 63n, M - 1n, M]

export interface Inputs { quick: bigint[][]; probes: bigint[][]; grid: bigint[][]; workload: bigint[][] }
export function targetInputs(t: Target): Inputs {
  const r = rng(0x5eedn + BigInt(t.name.length))
  const w = rng(0xca11n + BigInt(t.name.length))
  if (t.domain === "small") {
    const small = (g: () => bigint) => 40n + (g() % 121n)
    return {
      quick: [[3n], [10n], [17n]],
      probes: [0n, 1n, 2n, 4n, 5n, 6n, 7n, 8n, 9n, 12n, 20n, 31n, 50n, 64n, 100n, 128n].map(n => [n]),
      grid: Array.from({ length: 256 }, (_, n) => [BigInt(n)]),
      workload: Array.from({ length: 8 }, () => [small(w)]),
    }
  }
  if (t.arity === 1)
    return {
      quick: [[13n], [0xdeadbeefn], [(1n << 40n) + 5n]],
      probes: [...[0n, 1n, 2n, 3n, M, M - 1n, 1n << 63n, (1n << 63n) - 1n, 1n << 32n, 7n, 255n].map(n => [n]), ...Array.from({ length: 5 }, () => [r()])],
      grid: uniq([...Array.from({ length: 256 }, (_, n) => [BigInt(n)]), ...EDGES.map(e => [e])]),
      workload: Array.from({ length: 8 }, () => [w()]),
    }
  const quick = t.checked ? [[13n, 7n], [M, 2n], [1n << 63n, 1n << 63n]] : [[13n, 7n], [0xdeadbeefn, 0x1234n], [3n, (1n << 40n) + 5n]]
  const edgePairs = [[0n, 0n], [0n, 1n], [1n, 0n], [1n, 1n], [2n, 1n], [1n, 2n], [M, 1n], [1n, M], [M, M], [M, 2n], [2n, M], [0n, M]]
  const grid: bigint[][] = []
  for (let a = 0n; a < 16n; a++) for (let b = 0n; b < 16n; b++) grid.push([a, b])
  for (const a of EDGES) for (const b of EDGES) grid.push([a, b])
  return {
    quick,
    probes: [...edgePairs, ...Array.from({ length: 4 }, () => [r(), r()])],
    grid: uniq(grid),
    workload: Array.from({ length: 8 }, () => [w(), w()]),
  }
}

export interface TreeInputs { quick: JsTree[][]; probes: JsTree[][]; grid: JsTree[][]; workload: JsTree[][] }
export function treeTargetInputs(t: Target): TreeInputs {
  const n = J.nat
  if (t.domain === "nat") {
    if (t.arity === 1)
      return {
        quick: [[n(3)], [n(10)], [n(17)]],
        probes: [0, 1, 2, 4, 5, 7, 9, 12, 20, 31].map(k => [n(k)]),
        grid: Array.from({ length: 41 }, (_, k) => [n(k)]),
        workload: [[n(200)]],
      }
    const grid: JsTree[][] = []
    for (let a = 0; a <= 12; a++) for (let b = 0; b <= 12; b++) grid.push([n(a), n(b)])
    return {
      quick: [[n(3), n(4)], [n(10), n(2)], [n(2), n(9)]],
      probes: [[0, 0], [0, 3], [3, 0], [1, 1], [5, 2], [2, 5], [7, 7], [12, 4], [4, 12], [20, 31]].map(([a, b]) => [n(a), n(b)]),
      grid,
      workload: [[n(200), n(150)]],
    }
  }
  // lists of small trees: every list of length <= 3 over four items, then longer distinct ones
  const items = [J.leaf, J.stem(J.leaf), n(1), J.fork(n(2), J.leaf)]
  const lists: JsTree[][] = [[]]
  for (let len = 1; len <= 3; len++) for (const xs of lists.filter(l => l.length === len - 1)) for (const x of items) lists.push([...xs, x])
  const longer = Array.from({ length: 9 }, (_, k) => Array.from({ length: k + 4 }, (_, i) => n(i)))
  return {
    quick: [[J.list([n(1), n(2), n(3)])], [J.list([])], [J.list([J.stem(J.leaf), n(5)])]],
    probes: [[], [n(4)], [n(4), n(5)], [J.leaf, J.leaf], [n(1), n(2), n(3), n(4), n(5)], items, Array.from({ length: 12 }, (_, i) => n(i % 3))].map(xs => [J.list(xs)]),
    grid: [...lists, ...longer].map(xs => [J.list(xs)]),
    workload: [[J.list(Array.from({ length: 200 }, (_, i) => n(i % 7)))]],
  }
}

// ---- V8

const STATUS_CODES: WasmStatus[] = ["Done", "Fuel", "DivZero", "OOB", "Trap", "Underflow", "BadLocal"]
interface Emitted { run(...args: bigint[]): bigint; status(): number; memory?: WebAssembly.Memory }
export interface V8Module { run(args: bigint[]): { status: WasmStatus; value: bigint }; ex: Emitted; signed: (args: bigint[]) => bigint[] }
export async function v8Module(bytes: Uint8Array<ArrayBuffer>, mem: bigint[] = []): Promise<V8Module> {
  const { instance } = await WebAssembly.instantiate(bytes, {})
  const ex = instance.exports as unknown as Emitted
  if (ex.memory) {
    const view = new BigUint64Array(ex.memory.buffer)
    mem.forEach((w, i) => { view[i] = w })
  }
  const signed = (args: bigint[]) => args.map(a => BigInt.asIntN(64, a))
  return {
    ex, signed,
    run(args) {
      const value = BigInt.asUintN(64, ex.run(...signed(args)))
      return { status: STATUS_CODES[ex.status()], value }
    },
  }
}

/// V8 running a tree program, the session's term algebra behind its env imports.
export interface V8TreeModule { run(args: number[]): { status: WasmStatus; handle: number } }
export async function v8TreeModule(s: WasmEvalSession, bytes: Uint8Array<ArrayBuffer>): Promise<V8TreeModule> {
  const N = Number, B = BigInt
  const cls = (h: bigint) => s.classify!(N(h))
  const env = {
    t_tag: (h: bigint) => B(["leaf", "stem", "fork"].indexOf(cls(h).tag)),
    t_child0: (h: bigint) => { const c = cls(h); return B(c.tag === "leaf" ? s.leaf() : c.tag === "stem" ? c.child : c.left) },
    t_child1: (h: bigint) => { const c = cls(h); return B(c.tag === "fork" ? c.right : s.leaf()) },
    t_mk_stem: (c: bigint) => B(s.stem(N(c))),
    t_mk_fork: (l: bigint, r: bigint) => B(s.fork(N(l), N(r))),
    t_eq: (a: bigint, b: bigint) => (s.equal!(N(a), N(b)) ? 1n : 0n),
    t_apply: (f: bigint, x: bigint) => B(s.apply(N(f), N(x))),
  }
  const { instance } = await WebAssembly.instantiate(bytes, { env })
  const ex = instance.exports as unknown as Emitted
  return {
    run(args) {
      const h = N(ex.run(...args.map(B)))
      return { status: STATUS_CODES[ex.status()], handle: h }
    },
  }
}

// ---- The pipeline

export type CertKind = "kernel-certified" | "kernel-step-and-inductive" | "bounded-exhaustive"
/// strongest first
export const CERT_RANK: Record<CertKind, number> = { "kernel-certified": 2, "kernel-step-and-inductive": 1, "bounded-exhaustive": 0 }
interface Expect { status: WasmStatus; value: bigint; h: number }

export interface KernelCheck {
  applicable: boolean
  ok: boolean
  ms: number
  /// each kernel check run, by name, and whether the kernel accepted it
  lemmas?: { name: string; ok: boolean; ms: number }[]
  why?: string
}

export interface Verification {
  ok: boolean
  certKind: CertKind | null
  kernel: KernelCheck
  gridInputs: number
  v8Inputs: number
  edgeInputs: number
  failure?: string
  ms: number
}

export interface SearchResult {
  target: string
  round: string
  winner: Candidate | null
  verification: Verification | null
  proposed: number
  killedQuick: number
  killedProbe: number
  fastSurvived: number
  verified: number
  badSurvivedFast: number
  totalBad: number
  /// hit rate: verified / proposed
  p: number
  /// leak rate past the whole fast refuter: bad candidates reaching stage 3 / all bad
  q: number
  /// leak rate past the 3 quick probes alone
  qQuick: number
  cPropMs: number
  cFastMs: number
  cVerMs: number
  stage3Runs: number
  eSearchMs: number | null
  wallMs: number
}

export interface Calibration {
  inputs: number
  specNs: number
  gradeNs: number
  jitNs: number
  v8Ns: number
  ops: number
  misses: number
}

export interface Q3 { eSearchMs: number | null; deltaTMs: number; breakEvenN: number | null }
export function q3(r: SearchResult, c: Calibration): Q3 {
  const deltaTMs = (c.specNs - c.jitNs) / 1e6
  const breakEvenN = r.eSearchMs !== null && deltaTMs > 0 ? Math.ceil(r.eSearchMs / deltaTMs) : null
  return { eSearchMs: r.eSearchMs, deltaTMs, breakEvenN }
}

/// E_search from per-candidate costs: (C_prop + C_fast + (p + (1 - p) q) C_ver) / p.
export function eSearch(proposed: number, verified: number, badSurvived: number, totalBad: number, propMs: number, fastMs: number, verMs: number, verRuns: number): number | null {
  if (proposed === 0 || verified === 0) return null
  const p = verified / proposed, q = totalBad ? badSurvived / totalBad : 0
  const cVer = verRuns ? verMs / verRuns : 0
  return (propMs / proposed + fastMs / proposed + (p + (1 - p) * q) * cVer) / p
}

const hostSource = (targets: Target[]) => `open use "../kernel/prelude.disp"
open use "../nat.disp"
open use "../list.disp"
open use "../option.disp"
open use raw "u64.disp"
open use raw "isa.disp"
open use raw "eval.disp"
open use "morphism.disp"
open use "proofs.disp"
exec := Wasm.exec_raw
cert_ok := Wasm.proof_ok
${targets.map(t => `spec_${t.name} := ${t.spec}`).join("\n")}
${targets.filter(t => t.kernel).map(t => `kspec_${t.name} := ${t.kernel!.spec}`).join("\n")}
${targets.filter(t => t.loop).map(t => `kpost_${t.name} := ${t.loop!.post}`).join("\n")}
let k := {n} => WInstr.Const(U64.of_nat(n))
ref_add_u64 := WFunc.new(2, 0, 0, [WInstr.LGet(0), WInstr.LGet(1), WInstr.Add])
ref_sat_sub_u64 := WFunc.new(2, 0, 0, [WInstr.LGet(0), WInstr.LGet(1), WInstr.LtU, WInstr.If([k(0)], [WInstr.LGet(0), WInstr.LGet(1), WInstr.Sub])])
ref_sum_to_n_closed := WFunc.new(1, 0, 0, [WInstr.LGet(0), WInstr.LGet(0), k(1), WInstr.Add, WInstr.Mul, k(2), WInstr.DivU])
ref_add_checked := WFunc.new(2, 1, 0, [WInstr.LGet(0), WInstr.LGet(1), WInstr.Add, WInstr.LTee(2), WInstr.LGet(0), WInstr.LtU, WInstr.If([WInstr.Trap], []), WInstr.LGet(2)])
ref_max_word := WFunc.new(0, 0, 0, [WInstr.Const(U64.max)])
ref_wt_nat_add := WTFunc.nat_add
ref_wt_nat_dbl := WTFunc.nat_dbl
ref_wt_nat_sat_sub := WTFunc.nat_sat_sub
ref_wt_list_len := WTFunc.list_len
ref_wt_list_rev := WTFunc.list_rev
// lib/wasm/proofs.disp's theorems, about the candidate given: its status and answer on any a, b
// and any fuel n + extra, for any primitives in its comparison's and operator's place
kernel_prim := certify_wasm_prim
kernel_if := certify_wasm_bin_if
// one pass of a tree candidate's own loop body on a symbolic state: [cons(h, tl), b] goes to
// post(h, tl, b) in n ops and Br 0 restarts the Loop; [t, b] leaves it in m ops
kernel_step := {cand, n, post} => {
	let body := loop_body_of(cand)
	let sn := succs(n)
	why_at(CHECK_DEPTH, 200000,
		{h : Tree} -> {tl : Tree} -> {b : Tree} -> {ops : Tree} -> {fuel : Tree} ->
			Eq(exec_seq(body, loop_state([cons(h, tl), b], ops, sn(fuel))), br_o(0, loop_state(post(h, tl, b), sn(ops), fuel))),
		{h, tl, b, ops, fuel} => t)
}
kernel_exit := {cand, m} => {
	let body := loop_body_of(cand)
	let sm := succs(m)
	why_at(CHECK_DEPTH, 200000,
		{b : Tree} -> {ops : Tree} -> {fuel : Tree} ->
			Eq(exec_seq(body, loop_state([t, b], ops, sm(fuel))), next_o(loop_state([t, b], sm(ops), fuel))),
		{b, ops, fuel} => t)
}
// the inductions: what the passes build is the spec
acc_add := {go} => mk_cert_add_acc(go)
acc_len := {go} => mk_cert_len_acc(go)
acc_rev := {go} => mk_cert_rev_acc(go)
// lib/list.disp's List.len and List.rev are core's length and reverse (each checked when go is
// given: pair_snd(pair(go, x)) is x, but not before go is known)
let LT := List(Tree)
let later := {go, x} => pair_snd(pair(go, x))
let rec pf_len_bridge := {xs} => if (xs.is_nil) { t } else { pf_len_bridge(xs.tail) }
bridge_len := {go} => why_at(CHECK_DEPTH, CHECK_FUEL, {xs : LT} -> Eq(List.len(xs), length(xs)), later(go, pf_len_bridge))
let rec pf_app_bridge := {ys, zs} => if (ys.is_nil) { t } else { pf_app_bridge(ys.tail, zs) }
let T_app_bridge := {ys : LT} -> {zs : LT} -> Eq(List.append(ys, zs), append(ys, zs))
let rec pf_rev_bridge := {xs} => if (xs.is_nil) { t } else { seq(pf_rev_bridge(xs.tail), as(T_app_bridge, pf_app_bridge)(reverse(xs.tail), [xs.head])) }
bridge_rev := {go} => why_at(CHECK_DEPTH, CHECK_FUEL, {xs : LT} -> Eq(List.rev(xs), reverse(xs)), later(go, pf_rev_bridge))
`

export interface SearchOpts {
  round?: string
  maxProposals?: number
  /// run the kernel half of stage 3 (default true; tests turn it off to stay fast)
  kernel?: boolean
}

/// Ops along the longest path of a body without loops (an upper bound on any run's ops).
export function maxPathOps(body: WInstr[]): number | null {
  let n = 0
  for (const i of body) {
    if (i.op === "Loop" || i.op === "Block" || i.op === "Br" || i.op === "BrIf") return null
    n += 1
    if (i.op === "If") {
      const a = maxPathOps(i.then), b = maxPathOps(i.else)
      if (a === null || b === null) return null
      n += Math.max(a, b)
    }
  }
  return n
}
/// The binary ops a body uses.
const opsUsed = (body: WInstr[]): Set<string> => {
  const out = new Set<string>()
  const go = (b: WInstr[]) => {
    for (const i of b) {
      if (i.op === "If") { go(i.then); go(i.else) } else if (i.op === "Block" || i.op === "Loop") go(i.body)
      else if (!["Const", "LGet", "LSet", "LTee", "Drop", "Ret", "Trap", "Load", "Store", "Br", "BrIf"].includes(i.op)) out.add(i.op)
    }
  }
  go(body)
  return out
}
/// A tree peel loop `[loop [cond…, if [then…] []], lget r]`: its pieces, or null.
export function peelShape(fn: WFunc): { cond: WInstr[]; then: WInstr[]; ret: number } | null {
  const [lp, ret] = fn.body
  if (fn.body.length !== 2 || lp.op !== "Loop" || ret.op !== "LGet") return null
  const last = lp.body[lp.body.length - 1]
  if (!last || last.op !== "If" || last.else.length !== 0) return null
  return { cond: lp.body.slice(0, -1), then: last.then, ret: ret.i }
}

export class Flywheel {
  readonly s: WasmEvalSession
  readonly b: TreeBuilder
  readonly hostMs: number
  #defs = new Map<string, number>()
  #expects = new Map<string, Expect>()
  #keep: number[] = []
  #inductions = new Map<string, { name: string; ok: boolean; ms: number }[]>()

  constructor(targets: Target[] = Object.values(TARGETS)) {
    this.s = wasmEvalBackend.createSession()
    const t0 = performance.now()
    const decls = parseProgram(hostSource(targets), resolve(REPO, "lib/wasm/_flywheel_host.disp"), { session: this.s as never }) as unknown as { kind: string; name: string; tree: number }[]
    for (const d of decls) if (d.kind === "Def") this.#defs.set(d.name, d.tree)
    this.hostMs = performance.now() - t0
    this.b = treeBuilder(this.s)
  }

  def(name: string): number {
    const h = this.#defs.get(name)
    if (h === undefined) throw new Error(`flywheel host defines no ${name}`)
    return h
  }

  dispose(): void { this.s.dispose() }

  #apply(f: number, args: number[]): number {
    return args.reduce((acc, a) => this.s.apply(acc, a), f)
  }

  /// The spec's answer on `args`, as wasm_exec must report it (cached; its trees are kept).
  expect(t: Target, args: bigint[]): Expect {
    const key = `${t.name}:${args.join(",")}`
    const hit = this.#expects.get(key)
    if (hit) return hit
    const out = this.#apply(this.def(`spec_${t.name}`), args.map(a => this.b.u64(a)))
    let e: Expect
    if (t.checked) {
      const c = this.s.classify!(out)
      if (c.tag !== "fork") throw new Error("checked spec: not an Option")
      e = this.s.equal!(c.left, this.b.str("Some"))
        ? { status: "Done", value: readU64(this.s, c.right), h: c.right }
        : { status: "Trap", value: 0n, h: this.b.u64(0n) }
    } else e = { status: "Done", value: readU64(this.s, out), h: out }
    this.#expects.set(key, e)
    this.#keep.push(e.h)
    return e
  }

  /// A tree spec's answer on `args` (Nat.add, List.rev, ...): the tree handle (cached, kept).
  expectTree(t: Target, args: JsTree[]): number {
    const key = `${t.name}:${args.map(a => a.id).join(",")}`
    const hit = this.#expects.get(key)
    if (hit) return hit.h
    const h = this.#apply(this.def(`spec_${t.name}`), args.map(a => this.b.fromJs(a)))
    this.#expects.set(key, { status: "Done", value: 0n, h })
    this.#keep.push(h)
    return h
  }

  #keepAll(): number[] { return [...this.b.roots(), ...this.#keep] }

  /// wasm-eval's native graded `wasm_exec` on `prog`, compared tree for tree with the spec.
  #gradedMatches(prog: number, input: number, e: { status: WasmStatus; h: number }): boolean {
    const r = this.#apply(this.def("exec"), [prog, input])
    const c = this.s.classify!(r)
    if (c.tag !== "fork" || !this.s.equal!(c.left, this.b.str(e.status))) return false
    if (e.status !== "Done") return true
    const v = this.s.classify!(c.right)
    return v.tag === "fork" && this.s.equal!(v.left, e.h)
  }

  /// Graded and Cranelift side by side; both must give the spec's answer.
  #measuredMatches(prog: number, args: bigint[], e: Expect, fuel: number): boolean {
    const m = this.s.wasmMeasure(prog, args, [], fuel, 1)
    if (!m || m.status !== e.status || (e.status === "Done" && BigInt(m.value) !== e.value)) return false
    return m.jitError != null || m.agree === true
  }

  /// The same over trees (wasmMeasureTree): the answer must be the spec's tree.
  #measuredTreeMatches(prog: number, args: number[], h: number, fuel: number): boolean {
    const m = this.s.wasmMeasureTree(prog, args, [], fuel, 1)
    if (!m || m.status !== "Done" || !this.s.equal!(m.valueHandle, h)) return false
    return m.jitError != null || m.agree === true
  }

  /// Stage 3, kernel half, for a word program: proofs.disp's certify_wasm_prim or
  /// certify_wasm_bin_if on this very candidate. Applicable when the program has no loops and
  /// no memory and uses only the theorem's primitives (any other would be run on unknown words).
  certifyKernel(t: Target, fn: WFunc): KernelCheck {
    const k = t.kernel
    if (!k) return { applicable: false, ok: false, ms: 0, why: "no kernel theorem for this target" }
    const n = maxPathOps(fn.body)
    const allowed = new Set<string>(k.via === "if" ? [k.ctag, k.otag] : [k.otag])
    const foreign = [...opsUsed(fn.body)].filter(op => !allowed.has(op))
    if (fn.isTree || n === null || fn.memWords !== 0 || fn.arity !== t.arity || foreign.length)
      return { applicable: false, ok: false, ms: 0, why: n === null ? "loops" : foreign.length ? `uses ${foreign.join(", ")}` : "shape" }
    const t0 = performance.now()
    const args = k.via === "if"
      ? [this.b.str(k.ctag), this.b.str(k.otag), this.b.nat(n), this.b.func(fn), this.def(`kspec_${t.name}`)]
      : [this.b.str(k.otag), this.b.nat(n), this.b.func(fn), this.def(`kspec_${t.name}`)]
    const cert = this.#apply(this.def(k.via === "if" ? "kernel_if" : "kernel_prim"), args)
    const ok = this.s.equal!(this.s.apply(this.def("cert_ok"), cert), this.b.leaf)
    const ms = performance.now() - t0
    return { applicable: true, ok, ms, lemmas: [{ name: k.via === "if" ? "certify_wasm_bin_if" : "certify_wasm_prim", ok, ms }] }
  }

  #cert(name: string, f: () => number): { name: string; ok: boolean; ms: number } {
    const t0 = performance.now()
    const ok = this.s.equal!(this.s.apply(this.def("cert_ok"), f()), this.b.leaf)
    return { name, ok, ms: performance.now() - t0 }
  }

  /// Stage 3, kernel half, for a tree peel loop: the step and exit lemmas on the candidate's own
  /// loop body, then (once per target) the induction from the accumulator to the spec.
  certifyTreeKernel(t: Target, fn: WFunc): KernelCheck {
    const L = t.loop
    if (!L) return { applicable: false, ok: false, ms: 0, why: "no loop lemmas for this target" }
    const shape = peelShape(fn)
    if (!fn.isTree || !shape || fn.arity + fn.numLocals !== 2 || fn.memWords !== 0 || fn.arity !== t.arity)
      return { applicable: false, ok: false, ms: 0, why: "not a peel loop over two locals" }
    const t0 = performance.now()
    const prog = this.b.func(fn)
    // the step first; a rejected step ends the check
    const lemmas = [this.#cert("loop step", () => this.#apply(this.def("kernel_step"), [prog, this.b.nat(shape.cond.length + 1 + shape.then.length), this.def(`kpost_${t.name}`)]))]
    if (lemmas[0].ok) lemmas.push(this.#cert("loop exit", () => this.#apply(this.def("kernel_exit"), [prog, this.b.nat(shape.cond.length + 1)])))
    // the answer is the accumulator only if the program returns that local
    if (shape.ret !== L.ret) lemmas.push({ name: `answers local ${L.ret}`, ok: false, ms: 0 })
    if (lemmas.every(l => l.ok)) {
      let ind = this.#inductions.get(L.acc + (L.bridge ?? ""))
      if (!ind) {
        ind = [this.#cert(`${L.acc}_acc induction`, () => this.s.apply(this.def(`acc_${L.acc}`), this.b.leaf))]
        if (L.bridge) ind.push(this.#cert(`${L.bridge} bridge`, () => this.s.apply(this.def(`bridge_${L.bridge}`), this.b.leaf)))
        this.#inductions.set(L.acc + (L.bridge ?? ""), ind)
        lemmas.push(...ind)
      } else lemmas.push(...ind.map(l => ({ ...l, ms: 0 })))
    }
    return { applicable: true, ok: lemmas.every(l => l.ok), ms: performance.now() - t0, lemmas }
  }

  /// Stage 3: the kernel where it applies, then the bounded grid on graded wasm_exec and on V8.
  async verify(t: Target, fn: WFunc, inputs?: Inputs | TreeInputs, useKernel = true): Promise<Verification> {
    if (t.kind === "tree") return this.#verifyTree(t, fn, (inputs as TreeInputs) ?? treeTargetInputs(t), useKernel)
    inputs = (inputs as Inputs) ?? targetInputs(t)
    const t0 = performance.now()
    let kernel: KernelCheck = { applicable: false, ok: false, ms: 0 }
    const fail = (failure: string): Verification => ({ ok: false, certKind: null, kernel, gridInputs: 0, v8Inputs: 0, edgeInputs: 0, failure, ms: performance.now() - t0 })
    const prog = this.b.func(fn)
    for (const a of inputs.grid) if (!this.#gradedMatches(prog, this.b.input(a, [], t.fuel), this.expect(t, a))) return fail(`graded wasm_exec disagrees with the spec on (${a.join(", ")})`)
    const bytes = this.s.wasmEmitBytes(prog)
    if (!bytes) return fail("no .wasm module (stack heights not static)")
    const v8 = await v8Module(bytes)
    for (const a of inputs.grid) {
      const e = this.expect(t, a), r = v8.run(a)
      if (r.status !== e.status || r.value !== (e.status === "Done" ? e.value : 0n)) return fail(`V8 disagrees with the spec on (${a.join(", ")})`)
    }
    const edges = hasLoop(fn.body) ? [] : t.edgeRef ?? []
    for (const { args, value } of edges) {
      const j = this.s.wasmRunJit(prog, args, [])
      if (!j || j.status !== "Done" || BigInt(j.value) !== value || v8.run(args).value !== value) return fail(`closed form wrong at (${args.join(", ")})`)
    }
    // the grid passed: the kernel decides whether it is more than bounded-exhaustive
    if (useKernel) kernel = this.certifyKernel(t, fn)
    return {
      ok: true, certKind: kernel.ok ? "kernel-certified" : "bounded-exhaustive", kernel,
      gridInputs: inputs.grid.length, v8Inputs: inputs.grid.length, edgeInputs: edges.length, ms: performance.now() - t0,
    }
  }

  async #verifyTree(t: Target, fn: WFunc, inputs: TreeInputs, useKernel: boolean): Promise<Verification> {
    const t0 = performance.now()
    let kernel: KernelCheck = { applicable: false, ok: false, ms: 0 }
    const fail = (failure: string): Verification => ({ ok: false, certKind: null, kernel, gridInputs: 0, v8Inputs: 0, edgeInputs: 0, failure, ms: performance.now() - t0 })
    const prog = this.b.func(fn)
    const show = (a: JsTree[]) => a.map(J.ternary).join(", ")
    for (const a of inputs.grid) {
      const h = this.expectTree(t, a)
      if (!this.#gradedMatches(prog, this.b.treeInput(a.map(x => this.b.fromJs(x)), [], t.fuel), { status: "Done", h })) return fail(`graded wasm_exec disagrees with the spec on (${show(a)})`)
    }
    const bytes = this.s.wasmEmitBytes(prog)
    if (!bytes) return fail("no .wasm module (stack heights not static)")
    const v8 = await v8TreeModule(this.s, bytes)
    for (const a of inputs.grid) {
      const r = v8.run(a.map(x => this.b.fromJs(x)))
      if (r.status !== "Done" || !this.s.equal!(r.handle, this.expectTree(t, a))) return fail(`V8 disagrees with the spec on (${show(a)})`)
    }
    if (useKernel) kernel = this.certifyTreeKernel(t, fn)
    return {
      ok: true, certKind: kernel.ok ? "kernel-step-and-inductive" : "bounded-exhaustive", kernel,
      gridInputs: inputs.grid.length, v8Inputs: inputs.grid.length, edgeInputs: 0, ms: performance.now() - t0,
    }
  }

  /// Stages 1-3 over a candidate stream, stopping at the first verified winner.
  async search(t: Target, gen: Iterator<Candidate>, opts: SearchOpts = {}): Promise<SearchResult> {
    const wall0 = performance.now()
    let quickOk: (prog: number) => boolean, probeOk: (prog: number) => boolean
    let inputs: Inputs | TreeInputs
    if (t.kind === "tree") {
      const ti = treeTargetInputs(t)
      inputs = ti
      for (const a of [...ti.quick, ...ti.probes, ...ti.grid]) this.expectTree(t, a)
      const quick = ti.quick.map(a => ({ h: this.expectTree(t, a), input: this.b.treeInput(a.map(x => this.b.fromJs(x)), [], t.fuel) }))
      this.#keep.push(...quick.map(q => q.input))
      const probes = ti.probes.map(a => ({ h: this.expectTree(t, a), args: a.map(x => this.b.fromJs(x)) }))
      quickOk = prog => quick.every(q => this.#gradedMatches(prog, q.input, { status: "Done", h: q.h }))
      probeOk = prog => probes.every(p => this.#measuredTreeMatches(prog, p.args, p.h, t.fuel))
    } else {
      const wi = targetInputs(t)
      inputs = wi
      for (const a of [...wi.quick, ...wi.probes, ...wi.grid]) this.expect(t, a)
      this.#keep.push(...wi.quick.map(a => this.b.input(a, [], t.fuel)))
      const quick = wi.quick.map(a => ({ e: this.expect(t, a), h: this.b.input(a, [], t.fuel) }))
      const probes = wi.probes.map(a => ({ a, e: this.expect(t, a) }))
      quickOk = prog => quick.every(({ e, h }) => this.#gradedMatches(prog, h, e))
      probeOk = prog => probes.every(({ a, e }) => this.#measuredMatches(prog, a, e, t.fuel))
    }
    const r: SearchResult = {
      target: t.name, round: opts.round ?? "", winner: null, verification: null,
      proposed: 0, killedQuick: 0, killedProbe: 0, fastSurvived: 0, verified: 0, badSurvivedFast: 0, totalBad: 0,
      p: 0, q: 0, qQuick: 0, cPropMs: 0, cFastMs: 0, cVerMs: 0, stage3Runs: 0, eSearchMs: null, wallMs: 0,
    }
    const max = opts.maxProposals ?? 200_000
    const BATCH = 4096
    this.s.beginScope!()
    try {
      while (r.proposed < max) {
        let t0 = performance.now()
        const next = gen.next()
        r.cPropMs += performance.now() - t0
        if (next.done) break
        const cand = next.value
        r.proposed++
        if (r.proposed % BATCH === 0) {
          this.s.endScope!(this.#keepAll())
          this.s.beginScope!()
        }

        t0 = performance.now()
        const prog = this.b.func(cand.fn)
        const q = quickOk(prog)
        const p = q && probeOk(prog)
        r.cFastMs += performance.now() - t0
        if (!q) { r.killedQuick++; continue }
        if (!p) { r.killedProbe++; continue }
        r.fastSurvived++

        t0 = performance.now()
        const v = await this.verify(t, cand.fn, inputs, opts.kernel ?? true)
        r.cVerMs += performance.now() - t0
        r.stage3Runs++
        if (!v.ok) { r.badSurvivedFast++; continue }
        r.verified++
        r.winner = cand
        r.verification = v
        break
      }
    } finally {
      this.s.endScope!(this.#keepAll())
    }
    r.totalBad = r.killedQuick + r.killedProbe + r.badSurvivedFast
    r.p = r.proposed ? r.verified / r.proposed : 0
    r.q = r.totalBad ? r.badSurvivedFast / r.totalBad : 0
    r.qQuick = r.totalBad ? (r.killedProbe + r.badSurvivedFast) / r.totalBad : 0
    r.eSearchMs = eSearch(r.proposed, r.verified, r.badSurvivedFast, r.totalBad, r.cPropMs, r.cFastMs, r.cVerMs, r.stage3Runs)
    r.wallMs = performance.now() - wall0
    return r
  }

  /// Stage 4 for a tree winner: the spec on the eager reducer (memo cleared, fresh inputs)
  /// against the graded interpreter and Cranelift (wasmMeasureTree) and V8 with env.t_* imports.
  async calibrateTree(t: Target, fn: WFunc, reps = 200): Promise<Calibration> {
    const inputs = treeTargetInputs(t).workload
    const prog = this.b.func(fn)
    let spec = 0, grade = 0, jit = 0, v8 = 0, ops = 0, misses = 0
    const mod = await v8TreeModule(this.s, this.s.wasmEmitBytes(prog)!)
    for (const a of inputs) {
      const args = a.map(x => this.b.fromJs(x))
      ;(this.s as unknown as { clearCaches(): void }).clearCaches()
      const t0 = performance.now()
      const want = this.#apply(this.def(`spec_${t.name}`), args)
      spec += (performance.now() - t0) * 1e6
      const m = this.s.wasmMeasureTree(prog, args, [], t.fuel * 10, reps)
      if (!m || m.jitNs == null || !m.agree || !this.s.equal!(m.valueHandle, want)) throw new Error(`calibrate ${t.name}: native run failed (${m?.jitError ?? m?.status})`)
      grade += m.gradeNs
      jit += m.jitNs
      ops += m.ops
      misses += m.misses
      for (let i = 0; i < reps; i++) mod.run(args)
      const t1 = performance.now()
      for (let i = 0; i < reps; i++) mod.run(args)
      v8 += ((performance.now() - t1) * 1e6) / reps
    }
    const n = inputs.length
    return { inputs: n, specNs: spec / n, gradeNs: grade / n, jitNs: jit / n, v8Ns: v8 / n, ops: ops / n, misses: misses / n }
  }

  /// Stage 4: per call, the spec on the eager reducer (memo cleared before each call, inputs
  /// unseen) against the graded interpreter, Cranelift and V8 on the same inputs.
  async calibrate(t: Target, fn: WFunc, reps = 2000): Promise<Calibration> {
    const inputs = targetInputs(t).workload
    const prog = this.b.func(fn)
    let spec = 0, grade = 0, jit = 0, v8 = 0, ops = 0, misses = 0
    const bytes = this.s.wasmEmitBytes(prog)
    const mod = bytes ? await v8Module(bytes) : null
    for (const a of inputs) {
      const args = a.map(x => this.b.u64(x))
      ;(this.s as unknown as { clearCaches(): void }).clearCaches()
      const t0 = performance.now()
      this.#apply(this.def(`spec_${t.name}`), args)
      spec += (performance.now() - t0) * 1e6
      const m = this.s.wasmMeasure(prog, a, [], t.fuel, reps)
      if (!m || m.jitNs == null || !m.agree) throw new Error(`calibrate ${t.name}: native run failed (${m?.jitError ?? m?.status})`)
      grade += m.gradeNs
      jit += m.jitNs
      ops += m.ops
      misses += m.misses
      if (mod) {
        const sa = mod.signed(a)
        const run = mod.ex.run
        for (let i = 0; i < reps; i++) run(...sa) // warm V8's tiers
        const t1 = performance.now()
        for (let i = 0; i < reps; i++) run(...sa)
        v8 += ((performance.now() - t1) * 1e6) / reps
      }
    }
    const n = inputs.length
    return { inputs: n, specNs: spec / n, gradeNs: grade / n, jitNs: jit / n, v8Ns: mod ? v8 / n : NaN, ops: ops / n, misses: misses / n }
  }

  /// The graded cost of `fn` on the target's workload: mean ops (the scorer's measure).
  gradedOps(t: Target, fn: WFunc): number {
    const prog = this.b.func(fn)
    const inputs = targetInputs(t).workload
    return inputs.reduce((n, a) => n + this.s.wasmMeasure(prog, a, [], t.fuel, 1)!.ops, 0) / inputs.length
  }

  /// Stage 4, locality: the same loads adjacent or a cache line apart.
  async locality(rows: LocalityCase[] = LOCALITY_CASES): Promise<LocalityRow[]> {
    const out: LocalityRow[] = []
    for (const c of rows) {
      const mk = c.wrap ? sumMemWrap : sumMem
      const fn = mk(c.stride, c.count, c.memWords)
      const mem = Array.from({ length: c.memWords }, (_, i) => BigInt((i * 7 + 1) & 0xff))
      const prog = this.b.func(fn)
      const fuel = 25 * c.count + 10
      const m = this.s.wasmMeasure(prog, [], mem, fuel, c.reps)
      if (!m || m.jitNs == null || !m.agree) throw new Error(`locality ${c.label}: native run failed`)
      // wasmMeasure resets the whole memory before each native rep: time that alone and subtract it
      const reset = this.s.wasmMeasure(this.b.func(mk(c.stride, 0, c.memWords)), [], mem, fuel, c.reps)!.jitNs!
      const mod = await v8Module(this.s.wasmEmitBytes(prog)!, mem)
      if (mod.run([]).value !== BigInt(m.value)) throw new Error(`locality ${c.label}: V8 disagrees`)
      for (let i = 0; i < c.reps; i++) mod.ex.run() // warm V8's tiers
      const t0 = performance.now()
      for (let i = 0; i < c.reps; i++) mod.ex.run()
      const v8Ns = ((performance.now() - t0) * 1e6) / c.reps
      out.push({ ...c, ops: m.ops, misses: m.misses, gradeNs: m.gradeNs, jitNs: m.jitNs, jitResetNs: reset, jitNetNs: m.jitNs - reset, v8Ns, value: BigInt(m.value) })
    }
    return out
  }
}

const hasLoop = (body: WInstr[]): boolean =>
  body.some(i => i.op === "Loop" || ((i.op === "Block") && hasLoop(i.body)) || (i.op === "If" && (hasLoop(i.then) || hasLoop(i.else))))

// ---- Locality programs (lib/wasm/morphism.disp's wasm_sum_mem)

/// sum `count` words at 0, stride, 2 * stride, ... of a `memWords` memory
export const sumMem = (stride: number, count: number, memWords: number): WFunc => W.func(0, 3, memWords, [
  W.block([W.loop([
    W.lget(1), W.const(count), W.bin("Eq"), W.brIf(1),
    W.lget(2), W.lget(0), W.load(0), W.bin("Add"), W.lset(2),
    W.lget(0), W.const(stride), W.bin("Add"), W.lset(0),
    W.lget(1), W.const(1), W.bin("Add"), W.lset(1),
    W.br(0),
  ])]),
  W.lget(2),
])

/// The same loop with the address masked to the buffer (memWords a power of 2), so a scan can
/// run past the end and wrap: enough loads that the work outweighs the per-rep memory reset.
export const sumMemWrap = (stride: number, count: number, memWords: number): WFunc => W.func(0, 3, memWords, [
  W.block([W.loop([
    W.lget(1), W.const(count), W.bin("Eq"), W.brIf(1),
    W.lget(2), W.lget(0), W.const(memWords - 1), W.bin("And"), W.load(0), W.bin("Add"), W.lset(2),
    W.lget(0), W.const(stride), W.bin("Add"), W.lset(0),
    W.lget(1), W.const(1), W.bin("Add"), W.lset(1),
    W.br(0),
  ])]),
  W.lget(2),
])

export interface LocalityCase { label: string; layout: "sequential" | "strided"; stride: number; count: number; memWords: number; reps: number; wrap?: boolean }
export interface LocalityRow extends LocalityCase {
  ops: number
  misses: number
  gradeNs: number
  /// Cranelift per rep, the memory reset included; jitNetNs without it (jitNs - jitResetNs)
  jitNs: number
  jitResetNs: number
  jitNetNs: number
  v8Ns: number
  value: bigint
}
export const LOCALITY_CASES: LocalityCase[] = [
  { label: "16 loads (morphism.disp)", layout: "sequential", stride: 1, count: 16, memWords: 16, reps: 2000 },
  { label: "16 loads (morphism.disp)", layout: "strided", stride: 8, count: 16, memWords: 128, reps: 2000 },
  { label: "128-word buffer", layout: "sequential", stride: 1, count: 16, memWords: 128, reps: 2000 },
  { label: "128-word buffer", layout: "strided", stride: 8, count: 16, memWords: 128, reps: 2000 },
  { label: "4096-word buffer", layout: "sequential", stride: 1, count: 512, memWords: 4096, reps: 5000 },
  { label: "4096-word buffer", layout: "strided", stride: 8, count: 512, memWords: 4096, reps: 5000 },
  { label: "1M-word buffer (8 MiB), wrapping", layout: "sequential", stride: 1, count: 1 << 22, memWords: 1 << 20, reps: 3, wrap: true },
  { label: "1M-word buffer (8 MiB), wrapping", layout: "strided", stride: 8, count: 1 << 22, memWords: 1 << 20, reps: 3, wrap: true },
]
