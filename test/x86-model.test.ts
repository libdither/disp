// End-to-end 3-way differential verification for the Disp x86-64 model (`lib/x86/`) and
// minimal W^X `mmap`/`mprotect` native runner (`evaluators/wasm-eval/crate/src/x86.rs`).
//
// For every program in the matrix, verifies exact 64-bit return value AND output memory parity:
//   1. High-level IR / JS oracle (`xir_eval` in `lib/x86/lower.disp`)
//   2. Pure-Disp small-step x86-64 semantics (`x86_exec` in `lib/x86/eval.disp`)
//   3. Real x86-64 hardware execution of bytes emitted by `lib/x86/emit.disp`
//      via `session.x86ExecDispBytes` and `session.x86ExecBytes`.
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import { wasmEvalBackend, wasmEvalAvailable, type WasmEvalSession } from "../src/eval/wasm-eval.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const U64_MASK = (1n << 64n) - 1n
const U64_MAX = U64_MASK
const I64_MIN = 1n << 63n
const I64_MAX = (1n << 63n) - 1n
const u64 = (n: bigint) => BigInt.asUintN(64, n)

// ---- Disp ternary codecs (matching lib/prelude.disp, lib/wasm/u64.disp, lib/x86/isa.disp)
const tPair = (a: string, b: string) => "2" + a + b
const tList = (xs: string[]) => xs.reduceRight((acc, x) => tPair(x, acc), "0")
const tNat = (n: number) => "20".repeat(n) + "0"

function tWord(v: bigint, width: number): string {
  if (width === 1) return v & 1n ? "0" : "10"
  const h = width / 2
  return tPair(tWord(v & ((1n << BigInt(h)) - 1n), h), tWord(v >> BigInt(h), h))
}
const tU64 = (v: bigint) => tWord(u64(v), 64)

type T = { k: 0 } | { k: 1; c: T } | { k: 2; l: T; r: T }
function parseTernary(s: string): T {
  let i = 0
  const go = (): T => {
    const ch = s[i++]
    if (ch === "0") return { k: 0 }
    if (ch === "1") return { k: 1, c: go() }
    if (ch === "2") return { k: 2, l: go(), r: go() }
    throw new Error(`bad ternary char ${ch} at ${i - 1}`)
  }
  return go()
}
function decNat(t: T): number {
  let n = 0
  let cur = t
  while (cur.k === 2 && cur.l.k === 0) { n++; cur = cur.r }
  return n
}
function decList(t: T): T[] {
  const out: T[] = []
  let cur = t
  while (cur.k === 2) { out.push(cur.l); cur = cur.r }
  return out
}
function decStr(t: T): string {
  return decList(t).map(c => String.fromCodePoint(decNat(c))).join("")
}
function decU64(t: T, width = 64): bigint {
  if (width === 1) return t.k === 0 ? 1n : 0n
  if (t.k !== 2) throw new Error("expected fork in U64 tree")
  const h = width / 2
  return decU64(t.l, h) | (decU64(t.r, h) << BigInt(h))
}

interface DecodedStatus {
  status: string
  value?: bigint
  mem?: bigint[]
}
function decStatus(s: string): DecodedStatus {
  const t = parseTernary(s)
  if (t.k !== 2) throw new Error(`unexpected XStatus tree: ${s}`)
  const tag = decStr(t.l)
  if (tag === "Done") {
    if (t.r.k !== 2) throw new Error("Done payload must be pair(value, mem)")
    return {
      status: "Done",
      value: decU64(t.r.l),
      mem: decList(t.r.r).map(w => decU64(w)),
    }
  }
  return { status: tag }
}

const HARNESS_SRC = `
open use raw "${join(ROOT, "lib/prelude.disp")}"
open use raw "${join(ROOT, "lib/list.disp")}"
open use raw "${join(ROOT, "lib/wasm/u64.disp")}"
open use raw "${join(ROOT, "lib/x86/isa.disp")}"
open use raw "${join(ROOT, "lib/x86/eval.disp")}"
open use raw "${join(ROOT, "lib/x86/emit.disp")}"
open use raw "${join(ROOT, "lib/x86/lower.disp")}"

let u := {n} => U64.of_nat(n)

// ---- 1. XIr programs lowered via x86_lower_ir
ir_add := XIr.Bin(XBinOp.Add, XIr.Var(0), XIr.Var(1))
ir_sub := XIr.Bin(XBinOp.Sub, XIr.Var(0), XIr.Var(1))
ir_affine := XIr.Bin(XBinOp.Add, XIr.Bin(XBinOp.Mul, XIr.Var(0), XIr.Var(1)), XIr.Var(2))
ir_bitmix := XIr.Bin(
	XBinOp.Or,
	XIr.Bin(XBinOp.And, XIr.Var(0), XIr.Var(1)),
	XIr.Bin(XBinOp.Xor, XIr.Var(2), XIr.Var(3))
)
ir_shift4 := XIr.Bin(
	XBinOp.Add,
	XIr.Bin(XBinOp.Shr, XIr.Bin(XBinOp.Shl, XIr.Var(0), XIr.Var(1)), XIr.Var(2)),
	XIr.Var(3)
)
ir_max_u := XIr.If(XIr.Bin(XBinOp.LtU, XIr.Var(0), XIr.Var(1)), XIr.Var(1), XIr.Var(0))
ir_min_s := XIr.If(XIr.Bin(XBinOp.LtS, XIr.Var(0), XIr.Var(1)), XIr.Var(0), XIr.Var(1))
ir_clamp_s := XIr.If(
	XIr.Bin(XBinOp.LtS, XIr.Var(0), XIr.Var(1)),
	XIr.Var(1),
	XIr.If(XIr.Bin(XBinOp.LeS, XIr.Var(0), XIr.Var(2)), XIr.Var(0), XIr.Var(2))
)
ir_sum_to_n := XIr.If(
	XIr.Bin(XBinOp.Eq, XIr.Var(0), XIr.Const(U64.zero)),
	XIr.Var(1),
	XIr.TailCall([
		XIr.Bin(XBinOp.Sub, XIr.Var(0), XIr.Const(U64.one)),
		XIr.Bin(XBinOp.Add, XIr.Var(1), XIr.Var(0))
	])
)
ir_fib := XIr.If(
	XIr.Bin(XBinOp.Eq, XIr.Var(0), XIr.Const(U64.zero)),
	XIr.Var(1),
	XIr.TailCall([
		XIr.Bin(XBinOp.Sub, XIr.Var(0), XIr.Const(U64.one)),
		XIr.Var(2),
		XIr.Bin(XBinOp.Add, XIr.Var(1), XIr.Var(2))
	])
)
ir_gcd := XIr.If(
	XIr.Bin(XBinOp.Eq, XIr.Var(0), XIr.Var(1)),
	XIr.Var(0),
	XIr.If(
		XIr.Bin(XBinOp.LtU, XIr.Var(0), XIr.Var(1)),
		XIr.TailCall([XIr.Var(0), XIr.Bin(XBinOp.Sub, XIr.Var(1), XIr.Var(0))]),
		XIr.TailCall([XIr.Bin(XBinOp.Sub, XIr.Var(0), XIr.Var(1)), XIr.Var(1)])
	)
)
// Dynamic indexed memory loop: sum mem[0..n) and store total at mem[0]
ir_mem_sum := XIr.If(
	XIr.Bin(XBinOp.Eq, XIr.Var(0), XIr.Const(U64.zero)),
	XIr.MemStore(XIr.Const(U64.zero), XIr.Var(1), XIr.Var(1)),
	XIr.Let(4, XIr.Bin(XBinOp.Sub, XIr.Var(0), XIr.Const(U64.one)),
		XIr.TailCall([
			XIr.Var(4),
			XIr.Bin(XBinOp.Add, XIr.Var(1), XIr.MemLoad(XIr.Var(4)))
		])
	)
)

// ---- 2. Lowered machine programs + emitted byte lists
p_add := x86_lower_ir(ir_add)
b_add := x86_emit(p_add)

p_sub := x86_lower_ir(ir_sub)
b_sub := x86_emit(p_sub)

p_affine := x86_lower_ir(ir_affine)
b_affine := x86_emit(p_affine)

p_bitmix := x86_lower_ir(ir_bitmix)
b_bitmix := x86_emit(p_bitmix)

p_shift4 := x86_lower_ir(ir_shift4)
b_shift4 := x86_emit(p_shift4)

p_max_u := x86_lower_ir(ir_max_u)
b_max_u := x86_emit(p_max_u)

p_min_s := x86_lower_ir(ir_min_s)
b_min_s := x86_emit(p_min_s)

p_clamp_s := x86_lower_ir(ir_clamp_s)
b_clamp_s := x86_emit(p_clamp_s)

p_sum_to_n := x86_lower_ir(ir_sum_to_n)
b_sum_to_n := x86_emit(p_sum_to_n)

p_fib := x86_lower_ir(ir_fib)
b_fib := x86_emit(p_fib)

p_gcd := x86_lower_ir(ir_gcd)
b_gcd := x86_emit(p_gcd)

p_mem_sum := x86_lower_ir(ir_mem_sum)
b_mem_sum := x86_emit(p_mem_sum)

// ---- 3. Hand-assembled Call/Ret subroutine program: 2 * (rdi + rsi) via helper at PC 5
p_call_helper := [
	XInstr.MovReg(Reg.RAX, Reg.RDI),
	XInstr.Add(Reg.RAX, Reg.RSI),
	XInstr.Call(5),
	XInstr.Call(5),
	XInstr.Ret,
	XInstr.Add(Reg.RAX, Reg.RAX),
	XInstr.Ret
]
b_call_helper := x86_emit(p_call_helper)

// ---- 4. Real Disp FO_IR (Fo.fn wire format) -> x86_lower_fo_fn -> x86_emit
fo_mem_swap := pair("FoFn", pair(pair(0, 2),
	pair("Let", pair(0, pair(
		pair("MemLoad", 0),
		pair("Let", pair(1, pair(
			pair("MemLoad", 1),
			pair("MemStore", pair(0, pair(
				pair("Var", 1),
				pair("MemStore", pair(1, pair(
					pair("Var", 0),
					pair("U64Nat", pair("add", pair(pair("U64Decode", pair("Var", 0)), pair("U64Decode", pair("Var", 1)))))
				)))
			)))
		)))
	)))
))
p_fo_mem_swap := match x86_lower_fo_fn(fo_mem_swap) { Some(p) => p, _ => [] }
b_fo_mem_swap := x86_emit(p_fo_mem_swap)

// ---- 5. Curried runner entrypoints
run_xir := {ir} => {args} => {mem} => {fuel} => xir_eval(ir, args, mem, fuel)
run_x86 := {prog} => {args} => {mem} => {fuel} => x86_exec(prog, args, mem, fuel)
`

interface DiffCase {
  name: string
  key: string
  hasIr?: boolean
  args: bigint[]
  mem?: bigint[]
  fuel?: number
  expected: bigint
  expectedMem?: bigint[]
}

const CASES: DiffCase[] = [
  { name: "add(19, 23) = 42", key: "add", hasIr: true, args: [19n, 23n], expected: 42n },
  { name: "add wraps mod 2^64 (U64_MAX + 1 = 0)", key: "add", hasIr: true, args: [U64_MAX, 1n], expected: 0n },
  { name: "add large 64-bit words", key: "add", hasIr: true, args: [0x1234_5678_9abc_def0n, 0xfedc_ba98_7654_3210n], expected: u64(0x1234_5678_9abc_def0n + 0xfedc_ba98_7654_3210n) },
  { name: "sub underflow (0 - 1 = U64_MAX)", key: "sub", hasIr: true, args: [0n, 1n], expected: U64_MAX },
  { name: "affine(6, 7, 5) = 47", key: "affine", hasIr: true, args: [6n, 7n, 5n], expected: 47n },
  { name: "affine wraps 64-bit mul+add", key: "affine", hasIr: true, args: [0x1_0000_0001n, 0x1_0000_0001n, 7n], expected: u64(0x1_0000_0001n * 0x1_0000_0001n + 7n) },
  { name: "bitmix 4 args", key: "bitmix", hasIr: true, args: [0xff0fn, 0x0ff0n, 0xaaaa_5555n, 0x5555_aaaan], expected: (0xff0fn & 0x0ff0n) | (0xaaaa_5555n ^ 0x5555_aaaan) },
  { name: "shift4 preserves RCX (arg3)", key: "shift4", hasIr: true, args: [5n, 6n, 2n, 11n], expected: ((5n << 6n) >> 2n) + 11n },
  { name: "max_u unsigned high-bit (U64_MAX vs 5)", key: "max_u", hasIr: true, args: [U64_MAX, 5n], expected: U64_MAX },
  { name: "max_u normal (17 vs 99)", key: "max_u", hasIr: true, args: [17n, 99n], expected: 99n },
  { name: "min_s signed negative (-5 vs 3 = -5)", key: "min_s", hasIr: true, args: [u64(-5n), 3n], expected: u64(-5n) },
  { name: "min_s signed extremes (I64_MIN vs I64_MAX)", key: "min_s", hasIr: true, args: [I64_MIN, I64_MAX], expected: I64_MIN },
  { name: "clamp_s(-10, -3, 5) = -3", key: "clamp_s", hasIr: true, args: [u64(-10n), u64(-3n), 5n], expected: u64(-3n) },
  { name: "clamp_s(2, -3, 5) = 2", key: "clamp_s", hasIr: true, args: [2n, u64(-3n), 5n], expected: 2n },
  { name: "clamp_s(99, -3, 5) = 5", key: "clamp_s", hasIr: true, args: [99n, u64(-3n), 5n], expected: 5n },
  { name: "sum_to_n(10, 0) = 55", key: "sum_to_n", hasIr: true, args: [10n, 0n], fuel: 400, expected: 55n },
  { name: "sum_to_n(0, 7) = 7", key: "sum_to_n", hasIr: true, args: [0n, 7n], fuel: 100, expected: 7n },
  { name: "fib(10, 0, 1) = 55", key: "fib", hasIr: true, args: [10n, 0n, 1n], fuel: 500, expected: 55n },
  { name: "gcd(48, 18) = 6", key: "gcd", hasIr: true, args: [48n, 18n], fuel: 400, expected: 6n },
  { name: "gcd(1071, 462) = 21", key: "gcd", hasIr: true, args: [1071n, 462n], fuel: 600, expected: 21n },
  {
    name: "mem_sum dynamic load loop + store",
    key: "mem_sum",
    hasIr: true,
    args: [4n, 0n],
    mem: [10n, 20n, 30n, 40n],
    fuel: 400,
    expected: 100n,
    expectedMem: [100n, 20n, 30n, 40n],
  },
  {
    name: "call_helper subroutine (4 * (11 + 13) = 96)",
    key: "call_helper",
    hasIr: false,
    args: [11n, 13n],
    fuel: 100,
    expected: 96n,
  },
  {
    name: "FO_IR bridge: mem_swap swaps [100, 250] and returns 350",
    key: "fo_mem_swap",
    hasIr: false,
    args: [],
    mem: [100n, 250n],
    fuel: 200,
    expected: 350n,
    expectedMem: [250n, 100n],
  },
]

describe.skipIf(!wasmEvalAvailable())("x86-64 Disp model ↔ emitted machine code ↔ native hardware", () => {
  let session: WasmEvalSession
  const defs = new Map<string, number>()

  beforeAll(() => {
    session = wasmEvalBackend.createSession()
    const items = parseProgram(HARNESS_SRC, join(ROOT, "test", "_x86_harness.disp"), { session: session as never }) as unknown as Array<{ kind: string; name: string; tree: number }>
    for (const item of items) {
      if (item.kind === "Def") defs.set(item.name, item.tree)
    }
  }, 60_000)

  afterAll(() => {
    session?.dispose()
  })

  const def = (name: string): number => {
    const h = defs.get(name)
    if (h === undefined) throw new Error(`missing harness def: ${name}`)
    return h
  }

  const runCurried4 = (fnName: string, pHandle: number, args: bigint[], mem: bigint[], fuel: number): DecodedStatus => {
    const aH = session.loadTernary(tList(args.map(tU64)))
    const mH = session.loadTernary(tList(mem.map(tU64)))
    const fH = session.loadTernary(tNat(fuel))
    const r1 = session.apply(def(fnName), pHandle)
    const r2 = session.apply(r1, aH)
    const r3 = session.apply(r2, mH)
    const r4 = session.apply(r3, fH)
    return decStatus(session.dumpTernary(r4))
  }

  it("reports native x86-64 support on x86_64 Unix and rejects empty code", () => {
    const expectedSupported = process.arch === "x64" && process.platform !== "win32"
    expect(session.x86Supported!()).toBe(expectedSupported)
    expect(() => session.x86ExecBytes!(new Uint8Array(), [], [])).toThrow(/empty/)
  })

  for (const c of CASES) {
    it(c.name, () => {
      const mem = c.mem ?? []
      const expectedMem = c.expectedMem ?? mem
      const fuel = c.fuel ?? 200

      // 1. High-level IR semantics (`xir_eval`), when lowered from `XIr`
      if (c.hasIr) {
        const irRes = runCurried4("run_xir", def(`ir_${c.key}`), c.args, mem, fuel)
        expect(irRes).toEqual({ status: "Done", value: c.expected, mem: expectedMem })
      }

      // 2. Pure-Disp x86-64 small-step operational semantics (`lib/x86/eval.disp`)
      const modelRes = runCurried4("run_x86", def(`p_${c.key}`), c.args, mem, fuel)
      expect(modelRes).toEqual({ status: "Done", value: c.expected, mem: expectedMem })

      // 3. Native hardware execution of `lib/x86/emit.disp` machine code (W^X mmap/mprotect)
      if (!session.x86Supported!()) return
      const bytesHandle = def(`b_${c.key}`)
      const hwDisp = session.x86ExecDispBytes!(bytesHandle, c.args, mem, 1)
      expect(BigInt(hwDisp.value)).toBe(c.expected)
      expect(hwDisp.memOut.map(BigInt)).toEqual(expectedMem)

      // Also verify decoding bytes in JS and executing via `x86ExecBytes(Uint8Array, ...)`
      const rawBytes = Uint8Array.from(decList(parseTernary(session.dumpTernary(bytesHandle))).map(decNat))
      expect(rawBytes.length).toBeGreaterThan(0)
      const hwRaw = session.x86ExecBytes!(rawBytes, c.args, mem, 2)
      expect(BigInt(hwRaw.value)).toBe(c.expected)
      expect(hwRaw.memOut.map(BigInt)).toEqual(expectedMem)
      expect(hwRaw.execNs).toBeGreaterThanOrEqual(0)
    })
  }

  it("hardware executes deep fib(90) loop emitted by pure Disp at native speed", () => {
    if (!session.x86Supported!()) return
    const hw = session.x86ExecDispBytes!(def("b_fib"), [90n, 0n, 1n], [], 100)
    expect(BigInt(hw.value)).toBe(2880067194370816120n)
    expect(hw.execNs).toBeLessThan(1_000_000) // < 1ms per call (typically ~100ns!)
  })
})
