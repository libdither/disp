// Differential conformance for the wasm-eval N-API backend, in two parts:
// - as a Session: the same checks as eval-eager-jit.test.ts against the TS eager oracle
//   (lambada benchmarks, randomized folds, loop detection, non-canonical handles);
// - as a Wasm-0/1 runner: each lib/wasm/morphism.disp program run four ways, which must agree:
//   1. the pure disp interpreter lib/wasm/eval.disp (a session with --no-native-intercept),
//   2. wasm-eval's native `wasm_exec` intercept (the same result tree, bit for bit),
//   3. the Cranelift JIT (`wasmMeasure`, `wasmRunJit`, `wasmJitRunTrees`),
//   4. V8 running the emitted module (`wasmEmitBytes` → `WebAssembly.instantiate`).
// - as a tree machine: `WTFunc` programs (tree ops over the session's own handles) through the
//   native `wasm_exec`, Cranelift (`wasmMeasureTree`, `wasmJitRunTrees`) and V8 with `env.t_*`
//   imports backed by the session (plus the pure eval.disp once lib/wasm runs tree ops);
// - verified morphisms: `registerWasmMorphism` on a disp `Nat.add`, which must answer exactly as
//   the reduction does, look the same to reflection, and spend no reduction steps.
//
// Gated on the built artifact (evaluators/wasm-eval/build-native.sh); skipped otherwise, so
// the default `npm test` needs no native toolchain.

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { readFileSync, existsSync } from "node:fs"
import { execFileSync } from "node:child_process"
import { fileURLToPath } from "node:url"
import { dirname, join, resolve } from "node:path"
import { eagerBackend } from "../src/eval/eager.js"
import { parseProgram } from "../src/compile.js"
import { sessionBatchRunner } from "../src/eval/batch.js"
import { wasmEvalBackend, wasmEvalAvailable, wasmEvalArtifactPath, type WasmEvalSession, type WasmStatus } from "../src/eval/wasm-eval.js"

const dispFold = (terms: string[], steps = 500_000_000): string =>
  sessionBatchRunner("eager", eagerBackend.createSession()).fold(terms, { remaining: steps })

const wasmFold = (terms: string[], budget = 4_000_000_000): string => {
  const s = wasmEvalBackend.createSession()
  try {
    return sessionBatchRunner("wasm-eval", s).fold(terms, { remaining: budget })
  } finally {
    s.dispose()
  }
}

// nat → ternary, mirroring lambada benchmark/run.sh `encode_nat` (LSB-first bit list).
function encodeNat(n: number): string {
  const bits: number[] = []
  for (let m = n; m > 0; m >>= 1) bits.push(m & 1)
  let r = "0"
  for (let i = bits.length - 1; i >= 0; i--) r = (bits[i] === 1 ? "210" : "20") + r
  return r
}
function makeNatList(start: number, stop: number, step: number): string {
  let r = "0"
  for (let k = stop; k !== start - step; k -= step) r = "2" + encodeNat(k) + r
  return r
}

const FIXTURE = join(dirname(fileURLToPath(import.meta.url)), "..", "bench", "programs", "lambada-benchmarks.json")
const programs: Record<string, string> = JSON.parse(readFileSync(FIXTURE, "utf8")).programs

const cases: Array<{ name: string; terms: string[]; expected?: string }> = [
  { name: "identity ∘ leaf → leaf", terms: ["21100", "0"], expected: "0" },
  { name: "value passthrough", terms: ["110"], expected: "110" },
  { name: "size(SIZE)", terms: [programs["size"], programs["size"]] },
  { name: "recursive-fib(8) = 34", terms: [programs["recursive-fib"], encodeNat(8)], expected: encodeNat(34) },
  { name: "silly-exp(4) = 16", terms: [programs["silly-exp"], encodeNat(4)], expected: encodeNat(16) },
  { name: "exercise-rules(30) = true", terms: [programs["exercise-rules"], encodeNat(30)], expected: "10" },
  { name: "merge-sort([6..1]) = [1..6]", terms: [programs["merge-sort"], makeNatList(6, 1, -1)], expected: makeNatList(1, 6, 1) },
]

const OMEGA = "212200022000" // S I I, so omega omega → omega omega

// ---- disp's encodings as ternary (lib/prelude.disp, lib/wasm/u64.disp, lib/wasm/isa.disp)
// pair = fork, nil = leaf, Nat = unary fork(leaf, n), String = list of codepoint Nats,
// a bit 1 = true = leaf and 0 = false = stem(leaf), U64 = depth-6 tree, low half first.
const tPair = (a: string, b: string) => "2" + a + b
const tList = (xs: string[]) => xs.reduceRight((acc, x) => tPair(x, acc), "0")
const tNat = (n: number) => "20".repeat(n) + "0"
const tStr = (s: string) => tList([...s].map(c => tNat(c.codePointAt(0)!)))
function tWord(v: bigint, width: number): string {
  if (width === 1) return v & 1n ? "0" : "10"
  const h = width / 2
  return tPair(tWord(v & ((1n << BigInt(h)) - 1n), h), tWord(v >> BigInt(h), h))
}
const tU64 = (v: bigint) => tWord(BigInt.asUintN(64, v), 64)
const tInstr = (tag: string, payload = "0") => tPair(tStr(tag), payload)
const tFunc = (arity: number, locals: number, memWords: number, body: string[]) =>
  tPair(tStr("WFunc"), tPair(tPair(tNat(arity), tNat(locals)), tPair(tNat(memWords), tList(body))))
const tInput = (args: bigint[], mem: bigint[], fuel: number) => tPair(tPair(tList(args.map(tU64)), tList(mem.map(tU64))), tNat(fuel))

type T = { k: 0 } | { k: 1; c: T } | { k: 2; l: T; r: T }
function parseTernary(s: string): T {
  let i = 0
  const go = (): T => {
    const c = s[i++]
    if (c === "0") return { k: 0 }
    if (c === "1") return { k: 1, c: go() }
    const l = go()
    return { k: 2, l, r: go() }
  }
  const t = go()
  if (i !== s.length) throw new Error(`trailing ternary at ${i}`)
  return t
}
const fork = (t: T): [T, T] => {
  if (t.k !== 2) throw new Error("expected a fork")
  return [t.l, t.r]
}
function decodeNat(t: T): number {
  let n = 0
  for (; t.k === 2; t = t.r) {
    if (t.l.k !== 0) throw new Error("not a Nat")
    n++
  }
  if (t.k !== 0) throw new Error("not a Nat")
  return n
}
function decodeList(t: T): T[] {
  const out: T[] = []
  for (; t.k === 2; t = t.r) out.push(t.l)
  if (t.k !== 0) throw new Error("not a List")
  return out
}
const decodeStr = (t: T) => String.fromCodePoint(...decodeList(t).map(decodeNat))
function decodeWord(t: T, width: number): bigint {
  if (width === 1) {
    if (t.k === 0) return 1n
    if (t.k === 1 && t.c.k === 0) return 0n
    throw new Error("not a bit")
  }
  const [lo, hi] = fork(t)
  return decodeWord(lo, width / 2) | (decodeWord(hi, width / 2) << BigInt(width / 2))
}
const decodeU64 = (t: T) => decodeWord(t, 64)

/// pair(status, pair(result, pair(mem_out, pair(ops, misses)))), lib/wasm/eval.disp's WResult
interface Graded { status: string; value: bigint; mem: bigint[]; ops: number; misses: number }
function decodeResult(ternary: string): Graded {
  const [st, r1] = fork(parseTernary(ternary))
  const [v, r2] = fork(r1)
  const [m, r3] = fork(r2)
  const [ops, misses] = fork(r3)
  return { status: decodeStr(st), value: decodeU64(v), mem: decodeList(m).map(decodeU64), ops: decodeNat(ops), misses: decodeNat(misses) }
}
/// wasmJitRunTrees' pair(status, pair(result, mem_out))
function decodeRun(ternary: string): { status: string; value: bigint; mem: bigint[] } {
  const [st, r1] = fork(parseTernary(ternary))
  const [v, m] = fork(r1)
  return { status: decodeStr(st), value: decodeU64(v), mem: decodeList(m).map(decodeU64) }
}

// The emitted module's status() codes (WStatus::code, evaluators/wasm-eval/crate/src/wasm/mod.rs).
const STATUS_CODES: WasmStatus[] = ["Done", "Fuel", "DivZero", "OOB", "Trap", "Underflow", "BadLocal"]
interface EmittedExports { run(...args: bigint[]): bigint; status(): number; memory?: WebAssembly.Memory }
async function runV8(bytes: Uint8Array<ArrayBuffer>, args: bigint[], mem: bigint[], memWords: number) {
  const { instance } = await WebAssembly.instantiate(bytes, {})
  const ex = instance.exports as unknown as EmittedExports
  const view = ex.memory ? new BigUint64Array(ex.memory.buffer) : null
  mem.slice(0, memWords).forEach((w, i) => { view![i] = w })
  const value = BigInt.asUintN(64, ex.run(...args.map(a => BigInt.asIntN(64, a))))
  return { status: STATUS_CODES[ex.status()], value, mem: view ? Array.from(view.slice(0, memWords)) : [] }
}

const U64_MAX = (1n << 64n) - 1n
const FUEL = 5000
const sixteen = Array.from({ length: 16 }, (_, i) => BigInt(i + 1))
const spread8 = sixteen.flatMap(x => [x, 0n, 0n, 0n, 0n, 0n, 0n, 0n])

/// Root defs naming each morphism.disp program (root-level defs are what parseProgram returns).
const PROGRAMS: Record<string, { memWords: number }> = {
  wasm_add_u64: { memWords: 0 }, wasm_add_checked: { memWords: 0 }, wasm_dbl_u64: { memWords: 0 },
  wasm_sat_sub_u64: { memWords: 0 }, wasm_mul_u64: { memWords: 0 }, wasm_sum_to_n: { memWords: 0 },
  wasm_sum_to_n_closed: { memWords: 0 }, wasm_fib_iter: { memWords: 0 },
  wasm_sum_mem_seq: { memWords: 16 }, wasm_sum_mem_strided: { memWords: 128 },
}
const HOST_SRC = `open use raw "../prelude.disp"
open use raw "u64.disp"
open use raw "isa.disp"
open use raw "eval.disp"
open use "morphism.disp"
exec := Wasm.exec_raw
w42 := U64.of_nat(42)
umax := U64.max
${Object.keys(PROGRAMS).map(p => `p_${p} := Wasm.${p.replace(/^wasm_/, "")}`).join("\n")}
`
const HOST_PATH = resolve("lib/wasm/_wasm_eval_host.disp")

interface Host { s: WasmEvalSession; def(name: string): number; run(prog: string, input: string): string }
function host(noNativeIntercept: boolean): Host {
  const s = wasmEvalBackend.createSession({ noNativeIntercept })
  const d = parseProgram(HOST_SRC, HOST_PATH, { session: s as never }) as unknown as Array<{ kind: string; name: string; tree: number }>
  const def = (name: string) => {
    const x = d.find(x => x.kind === "Def" && x.name === name)
    if (!x) throw new Error(`host defines no ${name}`)
    return x.tree
  }
  const exec = def("exec")
  const run = (prog: string, input: string) => s.dumpTernary(s.apply(s.apply(exec, def(`p_${prog}`)), s.loadTernary(input)))
  return { s, def, run }
}

type Expect = Partial<Graded>
interface WasmCase { prog: string; args: bigint[]; mem?: bigint[]; fuel?: number; expect?: Expect }
const wasmCases: WasmCase[] = [
  { prog: "wasm_add_u64", args: [2n, 3n], expect: { status: "Done", value: 5n, ops: 3, misses: 0 } },
  { prog: "wasm_add_u64", args: [U64_MAX, 2n], expect: { status: "Done", value: 1n } },
  { prog: "wasm_add_checked", args: [40n, 2n], expect: { status: "Done", value: 42n, ops: 8 } },
  { prog: "wasm_add_checked", args: [U64_MAX, 2n], expect: { status: "Trap", value: 0n } },
  { prog: "wasm_add_checked", args: [1n << 63n, 5n], expect: { status: "Done", value: (1n << 63n) + 5n } },
  { prog: "wasm_dbl_u64", args: [21n], expect: { status: "Done", value: 42n } },
  { prog: "wasm_dbl_u64", args: [1n << 63n], expect: { status: "Done", value: 0n } },
  { prog: "wasm_sat_sub_u64", args: [50n, 8n], expect: { status: "Done", value: 42n } },
  { prog: "wasm_sat_sub_u64", args: [8n, 50n], expect: { status: "Done", value: 0n } },
  { prog: "wasm_mul_u64", args: [6n, 7n], expect: { status: "Done", value: 42n } },
  { prog: "wasm_mul_u64", args: [U64_MAX, U64_MAX], expect: { status: "Done", value: 1n } },
  { prog: "wasm_mul_u64", args: [0xdead_beef_cafe_f00dn, 0x1234_5678_9abc_def1n] },
  { prog: "wasm_sum_to_n", args: [10n], expect: { status: "Done", value: 55n, ops: 137 } },
  { prog: "wasm_sum_to_n", args: [0n], expect: { status: "Done", value: 0n, ops: 7 } },
  { prog: "wasm_sum_to_n", args: [10n], fuel: 50, expect: { status: "Fuel", value: 0n, ops: 50 } },
  { prog: "wasm_sum_to_n_closed", args: [10n], expect: { status: "Done", value: 55n, ops: 7 } },
  { prog: "wasm_sum_to_n_closed", args: [1n << 32n], expect: { status: "Done", value: (((1n << 32n) * ((1n << 32n) + 1n)) & U64_MAX) / 2n } },
  { prog: "wasm_fib_iter", args: [10n], expect: { status: "Done", value: 55n } },
  { prog: "wasm_fib_iter", args: [1n], expect: { status: "Done", value: 1n } },
  { prog: "wasm_fib_iter", args: [90n], expect: { status: "Done", value: 2880067194370816120n } },
  { prog: "wasm_sum_mem_seq", args: [], mem: sixteen, expect: { status: "Done", value: 136n, misses: 2, mem: sixteen } },
  { prog: "wasm_sum_mem_strided", args: [], mem: spread8, expect: { status: "Done", value: 136n, misses: 16, mem: spread8 } },
]
// Random 64-bit operands for the arithmetic programs (fixed seed).
{
  let seed = 0x5eed_1234n
  const rnd64 = () => {
    seed = (seed * 6364136223846793005n + 1442695040888963407n) & U64_MAX
    return seed >> BigInt(Number(seed & 3n) * 16)
  }
  for (const prog of ["wasm_add_u64", "wasm_add_checked", "wasm_sat_sub_u64", "wasm_mul_u64"])
    for (let i = 0; i < 4; i++) wasmCases.push({ prog, args: [rnd64(), rnd64()] })
}
const caseName = (c: WasmCase) =>
  `${c.prog}(${c.args.map(a => (a === U64_MAX ? "max" : a.toString(16))).join(", ")})${c.fuel !== undefined ? ` fuel ${c.fuel}` : ""}`

describe.skipIf(!wasmEvalAvailable())("disp-eager ↔ wasm-eval differential conformance", () => {
  for (const c of cases) {
    it(c.name, () => {
      const oracle = dispFold(c.terms)
      expect(wasmFold(c.terms), `wasm-eval disagrees with eager on ${c.name}`).toBe(oracle)
      if (c.expected !== undefined) expect(oracle).toBe(c.expected)
    })
  }

  it("randomized small folds agree: eager ↔ wasm-eval", () => {
    let seed = 0xC0FFEE
    const rnd = () => {
      seed = (seed * 1103515245 + 12345) & 0x7fffffff
      return seed / 0x7fffffff
    }
    const genValue = (depth: number): string =>
      depth <= 0 || rnd() < 0.34 ? "0" : rnd() < 0.5 ? "1" + genValue(depth - 1) : "2" + genValue(depth - 1) + genValue(depth - 1)
    let compared = 0
    for (let i = 0; i < 50; i++) {
      const terms = [genValue(3), genValue(3)]
      let d: string, w: string
      try {
        d = dispFold(terms, 20_000_000)
      } catch {
        continue
      }
      try {
        w = wasmFold(terms, 20_000_000)
      } catch {
        continue
      }
      expect(w, `disagree on fold ${JSON.stringify(terms)}`).toBe(d)
      compared++
    }
    expect(compared, "randomized differential compared no cases — guard too strict").toBeGreaterThan(15)
  })

  it("reports a definite loop quickly", () => {
    expect(() => wasmFold([OMEGA, OMEGA])).toThrow(/loop detected/)
    const s = wasmEvalBackend.createSession()
    try {
      const d = parseProgram(`open use raw "../prelude.disp" {}\nspin := fix({self, x} => self(x))\n`,
        resolve("lib/tests/_loop_host.disp"), { session: s as never }) as unknown as Array<{ kind: string; name: string; tree: number }>
      const spin = d.find(x => x.kind === "Def" && x.name === "spin")!.tree
      const t0 = Date.now()
      expect(() => s.apply(spin, s.leaf())).toThrow(/loop detected/)
      expect(Date.now() - t0).toBeLessThan(2000)
    } finally {
      s.dispose()
    }
  })

  it("reports non-canonical handles", () => {
    const s = wasmEvalBackend.createSession()
    try {
      expect(s.canonicalHandles).toBe(false)
    } finally {
      s.dispose()
    }
  })
})

describe.skipIf(!wasmEvalAvailable())("wasm programs: pure eval.disp ↔ native wasm_exec ↔ Cranelift ↔ V8", () => {
  let pure: Host, native: Host
  beforeAll(() => {
    pure = host(true)
    native = host(false)
  }, 120_000)
  afterAll(() => {
    pure?.s.dispose()
    native?.s.dispose()
  })

  it("encodes words, strings and programs as disp does", () => {
    for (const h of [pure, native]) {
      expect(h.s.dumpTernary(h.def("w42"))).toBe(tU64(42n))
      expect(h.s.dumpTernary(h.def("umax"))).toBe(tU64(U64_MAX))
    }
    // wasm_add_u64 = w_func(2, 0, 0, [w_lget(0), w_lget(1), w_add])
    expect(native.s.dumpTernary(native.def("p_wasm_add_u64")))
      .toBe(tFunc(2, 0, 0, [tInstr("LGet", tNat(0)), tInstr("LGet", tNat(1)), tInstr("Add")]))
  })

  for (const c of wasmCases) {
    it(caseName(c), async () => {
      const mem = c.mem ?? []
      const fuel = c.fuel ?? FUEL
      const { memWords } = PROGRAMS[c.prog]
      const input = tInput(c.args, mem, fuel)

      // 1 ↔ 2: the definition and the intercept build the same result tree.
      const execsBefore = native.s.wasmCounters().execs
      const pureOut = pure.run(c.prog, input)
      const nativeOut = native.run(c.prog, input)
      expect(native.s.wasmCounters().execs, "the native wasm_exec never ran").toBeGreaterThan(execsBefore)
      expect(nativeOut, "native wasm_exec's result tree differs from eval.disp's").toBe(pureOut)
      const g = decodeResult(pureOut)
      expect(g.mem).toHaveLength(memWords)
      if (c.expect) expect(g).toMatchObject(c.expect)

      // 3: graded beside Cranelift, then Cranelift alone.
      const prog = native.def(`p_${c.prog}`)
      const m = native.s.wasmMeasure(prog, c.args, mem, fuel, 3)!
      expect(m, "wasmMeasure: not a WFunc").not.toBeNull()
      expect({ status: m.status, value: BigInt(m.value), mem: m.memOut.map(BigInt), ops: m.ops, misses: m.misses }).toEqual(g)
      if (g.status === "Fuel") {
        expect(m.jitNs ?? null, "native code ran on a run that ran out of fuel").toBeNull()
        return
      }
      expect(m.jitError ?? null).toBeNull()
      expect(m.agree).toBe(true)
      expect(m.jitStatus).toBe(g.status)
      const j = native.s.wasmRunJit(prog, c.args, mem)!
      expect({ status: j.status, value: BigInt(j.value), mem: j.memOut.map(BigInt) }).toEqual({ status: g.status, value: g.value, mem: g.mem })
      const jt = native.s.wasmJitRunTrees(prog, native.s.loadTernary(tList(c.args.map(tU64))), native.s.loadTernary(tList(mem.map(tU64))))
      expect(jt, "wasmJitRunTrees: malformed argument").not.toBeNull()
      expect(decodeRun(native.s.dumpTernary(jt!))).toEqual({ status: g.status, value: g.value, mem: g.mem })

      // 4: V8 on the emitted module.
      const bytes = native.s.wasmEmitBytes(prog)
      expect(bytes, "wasmEmitBytes: not emitted").not.toBeNull()
      expect(m.wasmBytesLen).toBe(bytes!.length)
      expect(await runV8(bytes!, c.args, mem, memWords)).toEqual({ status: g.status, value: g.value, mem: g.mem })
    })
  }

  it("the same sixteen loads: 2 misses adjacent, 16 a cache line apart", () => {
    for (const h of [pure, native]) {
      const seq = decodeResult(h.run("wasm_sum_mem_seq", tInput([], sixteen, FUEL)))
      const strided = decodeResult(h.run("wasm_sum_mem_strided", tInput([], spread8, FUEL)))
      expect([seq.misses, strided.misses]).toEqual([2, 16])
      expect(seq.ops).toBe(strided.ops)
      expect(seq.value).toBe(strided.value)
    }
    expect(pure.s.wasmCounters().execs, "the pure session ran the native wasm_exec").toBe(0)
  })

  // endScope frees ids for reuse; a cached decoded/compiled program for a freed handle must go
  // with it, so a different program landing on the same ids runs as itself. The scoped programs
  // differ only in their operator (every piece but the spine is already interned), so each
  // allocates about the same nodes and lands on the ids the last one freed.
  it("endScope drops cached programs for freed handles", async () => {
    const s = native.s, exec = native.def("exec")
    const withOp = (op: string) => tFunc(1, 0, 0, [tInstr("LGet", tNat(0)), tInstr("Const", tU64(7n)), tInstr(op)])
    const value = (prog: number, a: bigint) => decodeResult(s.dumpTernary(s.apply(s.apply(exec, prog), s.loadTernary(tInput([a], [], FUEL))))).value
    s.loadTernary(tInput([7n], [], FUEL)) // the input lives outside the scopes
    const base = s.wasmCounters().cachedPrograms

    const ids: number[] = []
    for (const [op, want] of [["Add", 14n], ["Mul", 49n], ["Sub", 0n], ["Or", 7n]] as const) {
      s.beginScope!()
      const prog = s.loadTernary(withOp(op))
      ids.push(prog)
      expect(value(prog, 7n), `wasm_exec on ${op}`).toBe(want)
      expect(BigInt(s.wasmMeasure(prog, [7n], [], FUEL)!.value), `wasmMeasure on ${op}`).toBe(want)
      expect(BigInt(s.wasmRunJit(prog, [7n], [])!.value), `wasmRunJit on ${op}`).toBe(want)
      expect((await runV8(s.wasmEmitBytes(prog)!, [7n], [], 0)).value, `V8 on ${op}`).toBe(want)
      expect(s.wasmCounters().cachedPrograms).toBeGreaterThan(base)
      s.endScope!([])
      expect(s.wasmCounters().cachedPrograms, "endScope left a freed program cached").toBe(base)
    }
    expect(ids.slice(1), `no program id was reused (${ids.join(", ")}); stale-cache reuse is untested`).toContain(ids[0])

    // Programs that survive their scope stay cached and correct.
    s.beginScope!()
    const kept = s.loadTernary(withOp("Xor"))
    expect(value(kept, 7n)).toBe(0n)
    s.endScope!([kept])
    expect(s.wasmCounters().cachedPrograms).toBe(base + 1)
    expect(value(kept, 1n)).toBe(6n)
    expect(BigInt(s.wasmRunJit(kept, [3n], [])!.value)).toBe(4n)
  })
})

// ---- tree programs (evaluators/wasm-eval/crate/src/wasm/programs.rs, the wt_* ones) ----
const W = {
  LGet: (n: number) => tInstr("LGet", tNat(n)), LSet: (n: number) => tInstr("LSet", tNat(n)),
  LTee: (n: number) => tInstr("LTee", tNat(n)), Const: (v: bigint) => tInstr("Const", tU64(v)),
  Load: (o: number) => tInstr("Load", tNat(o)), Store: (o: number) => tInstr("Store", tNat(o)),
  Block: (b: string[]) => tInstr("Block", tList(b)), Loop: (b: string[]) => tInstr("Loop", tList(b)),
  If: (t: string[], e: string[]) => tInstr("If", tPair(tList(t), tList(e))),
  Br: (d: number) => tInstr("Br", tNat(d)), BrIf: (d: number) => tInstr("BrIf", tNat(d)),
  op: (tag: string) => tInstr(tag),
}
const [TLeaf, TTag, TChild0, TChild1, TMkStem, TMkFork, TEq, Ret, Trap, Eq, Add, Sub] =
  ["TLeaf", "TTag", "TChild0", "TChild1", "TMkStem", "TMkFork", "TEq", "Ret", "Trap", "Eq", "Add", "Sub"].map(W.op)
const tTFunc = (arity: number, locals: number, memWords: number, body: string[]) =>
  tPair(tStr("WTFunc"), tPair(tPair(tNat(arity), tNat(locals)), tPair(tNat(memWords), tList(body))))
const assertTop = W.If([], [Trap])
const isTag = (local: number, tag: number) => [W.LGet(local), TTag, W.Const(BigInt(tag)), Eq]
const step = (local: number, op: string) => [W.LGet(local), W.Const(1n), op, W.LSet(local)]
const countSuccs = (l: number, c: number) => W.Block([W.Loop([
  ...isTag(l, 0), W.BrIf(1), ...isTag(l, 2), assertTop,
  W.LGet(l), TChild0, TLeaf, TEq, assertTop, W.LGet(l), TChild1, W.LSet(l), ...step(c, Add), W.Br(0)])])
const addSuccs = (l: number, c: number) => W.Block([W.Loop([
  W.LGet(c), W.Const(0n), Eq, W.BrIf(1), TLeaf, W.LGet(l), TMkFork, W.LSet(l), ...step(c, Sub), W.Br(0)])])
const walkList = (each: string[]) => W.Block([W.Loop([
  ...isTag(0, 0), W.BrIf(1), ...isTag(0, 2), assertTop, ...each, W.LGet(0), TChild1, W.LSet(0), W.Br(0)])])
const push = (child: string) => [W.LGet(2), W.LGet(3), child, W.Store(0), ...step(2, Add)]
/// has_tok with a `words`-word work stack
const hasTok = (words: number) => tTFunc(2, 2, words, [W.Const(0n), W.LGet(0), W.Store(0), W.Const(1n), W.LSet(2), W.Loop([
  W.LGet(2), W.Const(0n), Eq, W.If([TLeaf, TMkStem, Ret], []),
  W.LGet(2), W.Const(1n), Sub, W.LTee(2), W.Load(0), W.LSet(3),
  W.LGet(3), W.LGet(1), TEq, W.If([TLeaf, Ret], []),
  ...isTag(3, 0), W.BrIf(0), ...push(TChild0), ...isTag(3, 2), W.If(push(TChild1), []), W.Br(0)])])
const TREE_PROGS: Record<string, string> = {
  wt_nat_add: tTFunc(2, 1, 0, [W.Const(0n), W.LSet(2), countSuccs(0, 2), addSuccs(1, 2), W.LGet(1)]),
  wt_list_len: tTFunc(1, 1, 0, [walkList([TLeaf, W.LGet(1), TMkFork, W.LSet(1)]), W.LGet(1)]),
  wt_list_rev: tTFunc(1, 1, 0, [walkList([W.LGet(0), TChild0, W.LGet(1), TMkFork, W.LSet(1)]), W.LGet(1)]),
  wt_has_tok: hasTok(256),
}
/// test-only variants (not in the Rust program list)
const PROGS: Record<string, string> = { ...TREE_PROGS, wt_has_tok_16: hasTok(16) }
const T_TRUE = "0", T_FALSE = "10"
const natList = (xs: number[]) => tList(xs.map(tNat))
interface TreeCase { prog: string; args: string[]; expect: { status: WasmStatus; value?: string } }
const treeCases: TreeCase[] = [
  { prog: "wt_nat_add", args: [tNat(3), tNat(4)], expect: { status: "Done", value: tNat(7) } },
  { prog: "wt_nat_add", args: [tNat(0), tNat(0)], expect: { status: "Done", value: tNat(0) } },
  { prog: "wt_nat_add", args: [tNat(40), tNat(2)], expect: { status: "Done", value: tNat(42) } },
  { prog: "wt_nat_add", args: [tPair("10", "0"), tNat(1)], expect: { status: "Trap" } },
  { prog: "wt_nat_add", args: ["10", tNat(1)], expect: { status: "Trap" } },
  { prog: "wt_list_len", args: [natList([5, 6, 7])], expect: { status: "Done", value: tNat(3) } },
  { prog: "wt_list_len", args: [tPair("0", "10")], expect: { status: "Trap" } },
  { prog: "wt_list_rev", args: [natList([1, 2, 3, 4])], expect: { status: "Done", value: natList([4, 3, 2, 1]) } },
  { prog: "wt_list_rev", args: ["0"], expect: { status: "Done", value: "0" } },
  { prog: "wt_has_tok", args: [tPair(natList([3, 9, 4]), tNat(3)), tNat(9)], expect: { status: "Done", value: T_TRUE } },
  { prog: "wt_has_tok", args: [tPair(natList([3, 9, 4]), tNat(3)), tNat(12)], expect: { status: "Done", value: T_FALSE } },
  { prog: "wt_has_tok", args: ["0", "10"], expect: { status: "Done", value: T_FALSE } },
  { prog: "wt_has_tok", args: [tPair("0", "0"), "10"], expect: { status: "Done", value: T_FALSE } },
]
// a right spine deeper than the work stack overflows it
treeCases.push({ prog: "wt_has_tok_16", args: ["210".repeat(20) + "0", tNat(99)], expect: { status: "OOB" } })
treeCases.push({ prog: "wt_has_tok_16", args: ["210".repeat(12) + "0", tNat(99)], expect: { status: "Done", value: T_FALSE } })

/// pair(status, pair(result, pair(mem_out, pair(ops, misses)))), with raw trees as ternary
function decodeTreeResult(ternary: string) {
  const [st, r1] = fork(parseTernary(ternary))
  const [, r2] = fork(r1)
  const [, r3] = fork(r2)
  const [ops, misses] = fork(r3)
  return { status: decodeStr(st) as WasmStatus, ops: decodeNat(ops), misses: decodeNat(misses) }
}

/// The `result` of a `pair(status, pair(result, …))` handle.
function resultValue(s: WasmEvalSession, h: number): number {
  const outer = s.classify!(h)
  if (outer.tag !== "fork") throw new Error("not a result pair")
  const inner = s.classify!(outer.right)
  if (inner.tag !== "fork") throw new Error("not a result pair")
  return inner.left
}

/// V8 over the session's own handles: the module's env imports are the session's term algebra.
async function runV8Tree(s: WasmEvalSession, bytes: Uint8Array<ArrayBuffer>, args: number[]) {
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
  const ex = instance.exports as unknown as EmittedExports
  const h = N(ex.run(...args.map(B)))
  return { status: STATUS_CODES[ex.status()], handle: h }
}

const WAVE1A = readFileSync(resolve("lib/wasm/eval.disp"), "utf8").includes("TLeaf")
const WASM_CLI = join(dirname(wasmEvalArtifactPath()), "wasm-cli")

describe.skipIf(!wasmEvalAvailable())("tree programs: native wasm_exec ↔ Cranelift ↔ V8 (env.t_*)", () => {
  let native: Host, pure: Host | undefined
  beforeAll(() => {
    native = host(false)
    if (WAVE1A) pure = host(true)
  }, 120_000)
  afterAll(() => {
    native?.s.dispose()
    pure?.s.dispose()
  })

  it.skipIf(!existsSync(WASM_CLI))("TS-built WTFunc trees match the Rust encoder", () => {
    for (const [name, ternary] of Object.entries(TREE_PROGS))
      expect(execFileSync(WASM_CLI, ["tree", name], { encoding: "utf8" }).trim(), name).toBe(ternary)
  })

  for (const c of treeCases) {
    it(`${c.prog}(${c.args.map(a => (a.length > 24 ? a.slice(0, 12) + "…" : a)).join(", ")})`, async () => {
      const s = native.s, exec = native.def("exec")
      const prog = s.loadTernary(PROGS[c.prog])
      const args = c.args.map(a => s.loadTernary(a))
      const input = tPair(tPair(tList(c.args), "0"), tNat(FUEL * 100))

      // native wasm_exec (graded), and the pure definition when lib/wasm knows the tree ops
      const execsBefore = s.wasmCounters().execs
      const out = s.dumpTernary(s.apply(s.apply(exec, prog), s.loadTernary(input)))
      expect(s.wasmCounters().execs, "the native wasm_exec never ran").toBeGreaterThan(execsBefore)
      if (pure) expect(out, "native wasm_exec differs from eval.disp").toBe(pure.s.dumpTernary(pure.s.apply(pure.s.apply(pure.def("exec"), pure.s.loadTernary(PROGS[c.prog])), pure.s.loadTernary(input))))
      const g = decodeTreeResult(out)
      expect(g.status).toBe(c.expect.status)
      const valueTernary = s.dumpTernary(resultValue(s, s.loadTernary(out)))
      if (c.expect.value !== undefined) expect(valueTernary).toBe(c.expect.value)
      if (g.status !== "Done") expect(valueTernary, "a failed WTFunc answers the leaf").toBe("0")

      // Cranelift beside the graded run, then alone over tree lists
      const m = s.wasmMeasureTree(prog, args, [], FUEL * 100, 3)!
      expect(m, "wasmMeasureTree: not a program").not.toBeNull()
      expect({ status: m.status, ops: m.ops, misses: m.misses }).toEqual(g)
      expect(s.dumpTernary(m.valueHandle)).toBe(valueTernary)
      expect(m.jitError ?? null).toBeNull()
      expect(m.agree).toBe(true)
      const jt = s.wasmJitRunTrees(prog, s.loadTernary(tList(c.args)), s.leaf())!
      const [st] = fork(parseTernary(s.dumpTernary(jt)))
      expect(decodeStr(st)).toBe(g.status)
      expect(s.dumpTernary(resultValue(s, jt))).toBe(valueTernary)

      // V8 with the session as its tree host: the very same handles come back
      const v8 = await runV8Tree(s, s.wasmEmitBytes(prog)!, args)
      expect(v8.status).toBe(g.status)
      if (g.status === "Done") expect(v8.handle).toBe(m.valueHandle)
    })
  }
})

// A disp Nat.add written as lib/nat.disp's spec reads (a root file, so no verification cost).
const MORPH_SRC = `open use raw "../prelude.disp" {}
add := fix({self, a, b} => if (is_zero(a)) then b else succ(self(nat_pred(a), b)))
left := {x} => triage(t, {c} => c, {l, _r} => l, x)
shape := {x} => triage(0, {_} => 1, {_l, _r} => 2, x)
`
const MORPH_PATH = resolve("lib/wasm/_wasm_morphism_host.disp")

describe.skipIf(!wasmEvalAvailable())("registerWasmMorphism: Nat.add answered natively, invisible to reflection", () => {
  const load = () => {
    const s = wasmEvalBackend.createSession()
    const d = parseProgram(MORPH_SRC, MORPH_PATH, { session: s as never }) as unknown as Array<{ kind: string; name: string; tree: number }>
    const def = (n: string) => d.find(x => x.kind === "Def" && x.name === n)!.tree
    return { s, add: def("add"), left: def("left"), shape: def("shape") }
  }
  let m: ReturnType<typeof load>, plain: ReturnType<typeof load>
  beforeAll(() => {
    m = load()
    plain = load()
  }, 120_000)
  afterAll(() => {
    m?.s.dispose()
    plain?.s.dispose()
  })
  const reflect = (h: ReturnType<typeof load>, x: number) =>
    [h.s.dumpTernary(x), h.s.classify!(x).tag, h.s.dumpTernary(h.s.apply(h.left, x)), h.s.dumpTernary(h.s.apply(h.shape, x))]
  const add2 = (h: ReturnType<typeof load>, a: string, b: string) => {
    const steps0 = h.s.stats!().steps
    const t0 = performance.now()
    const r = h.s.apply(h.s.apply(h.add, h.s.loadTernary(a)), h.s.loadTernary(b))
    return { out: h.s.dumpTernary(r), steps: h.s.stats!().steps - steps0, ms: performance.now() - t0 }
  }

  it("registers, leaves the definition as it was, and answers with no reduction steps", () => {
    const before = reflect(m, m.add)
    expect(m.s.registerWasmMorphism(m.add, m.s.loadTernary(TREE_PROGS.wt_nat_add), 1)).toBe(false)
    expect(m.s.registerWasmMorphism(m.add, m.s.leaf(), 2)).toBe(false)
    expect(m.s.registerWasmMorphism(m.add, m.s.loadTernary(TREE_PROGS.wt_nat_add), 2)).toBe(true)
    expect(m.s.wasmCounters().morphisms).toBe(1)
    expect(reflect(m, m.add)).toEqual(before)
    expect(reflect(plain, plain.add)).toEqual(before)

    for (const [a, b] of [[0, 0], [3, 4], [0, 9], [12, 0], [2000, 3000]]) {
      const hits = m.s.wasmCounters().morphismHits
      const fast = add2(m, tNat(a), tNat(b))
      const slow = add2(plain, tNat(a), tNat(b))
      expect(fast.out, `add(${a}, ${b})`).toBe(slow.out)
      expect(fast.out).toBe(tNat(a + b))
      expect(fast.steps, "a morphism hit spends no reduction step").toBe(0)
      expect(slow.steps).toBeGreaterThan(0)
      expect(m.s.wasmCounters().morphismHits).toBe(hits + 1)
      if (a === 2000) console.log(`Nat.add(2000, 3000): reduced ${slow.steps} steps in ${slow.ms.toFixed(2)} ms; native 0 steps in ${fast.ms.toFixed(2)} ms`)
    }
  })

  it("a partial application reflects as the definition's own", () => {
    const part = m.s.apply(m.add, m.s.loadTernary(tNat(3)))
    const partPlain = plain.s.apply(plain.add, plain.s.loadTernary(tNat(3)))
    expect(reflect(m, part)).toEqual(reflect(plain, partPlain))
  })

  it("arguments outside Nat fall back to the definition, exactly", () => {
    const fb = m.s.wasmCounters().morphismFallbacks
    for (const bad of [tPair("10", "0"), "10", tPair("0", "10")]) {
      const fast = add2(m, bad, tNat(4))
      expect(fast.out, `add(${bad}, 4)`).toBe(add2(plain, bad, tNat(4)).out)
    }
    expect(m.s.wasmCounters().morphismFallbacks).toBe(fb + 3) // succ(stem) traps one level down
  })

  it("clearWasmMorphisms goes back to reduction", () => {
    m.s.clearWasmMorphisms()
    expect(m.s.wasmCounters().morphisms).toBe(0)
    expect(add2(m, tNat(2), tNat(2)).steps).toBeGreaterThan(0)
  })
})
