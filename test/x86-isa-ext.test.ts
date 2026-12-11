// End-to-End Verification Suite for x86-64 ISA Extensions (Div/IDiv, Byte Load8U/Store8,
// Scalar IEEE-754 F64 SSE2 XMM ops, 12-register `XIr` lowering, and standalone ELF64 benchmarks).
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { chmodSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { spawnSync } from "node:child_process"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { buildDispBinary } from "../scripts/disp.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const hasX86 = wasmEvalAvailable() && process.platform === "linux" && process.arch === "x64"

function f64ToU64(x: number): bigint {
  const buf = new ArrayBuffer(8)
  new DataView(buf).setFloat64(0, x, true)
  return new DataView(buf).getBigUint64(0, true)
}

function u64ToF64(bits: bigint): number {
  const buf = new ArrayBuffer(8)
  new DataView(buf).setBigUint64(0, BigInt.asUintN(64, bits), true)
  return new DataView(buf).getFloat64(0, true)
}

function u64BeDisp(bits: bigint): string {
  const b: number[] = []
  for (let i = 7; i >= 0; i--) b.push(Number((bits >> BigInt(i * 8)) & 0xffn))
  return `word_be(${b.join(", ")})`
}

describe.skipIf(!hasX86)("x86-64 ISA Extensions: DivU/IDiv, Load8U/Store8, F64 SSE2, and ELF64 Benchmarks", () => {
  let ws: WasmEvalSession

  beforeAll(() => {
    ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  })

  afterAll(() => {
    ws?.dispose()
  })

  function evalDispDef(code: string, defName: string): number {
    const file = join(ROOT, "lib/bench/._x86_ext_probe.disp")
    const decls = parseProgram(code, file, { session: ws as unknown as Session<Tree>, raw: true })
    const d = decls.find(x => x.kind === "Def" && x.name === defName)
    if (!d || d.kind !== "Def") throw new Error(`missing def ${defName}`)
    return d.tree as unknown as number
  }

  it("1. exact length == emitted-bytes invariant for all 18 new instructions (low, ext, and RSP/R12 SIB)", () => {
    const src = `
raw open use raw "../prelude.disp"
raw open use raw "../list.disp"
raw open use raw "../raw_util.disp"
raw open use raw "../x86/isa.disp"
raw open use raw "../x86/emit.disp"

raw let check_one := {ins} => raw_len(x86_emit_instr([], 0, ins)) == x86_instr_len(ins)

raw let rec check_all := {xs} =>
	match xs {
		[] => true,
		[h, ...tl] => check_one(h) && check_all(tl),
	}

raw all_lens_match := check_all([
	XInstr.DivU(Reg.RCX), XInstr.DivU(Reg.R10),
	XInstr.Cqo,
	XInstr.IDiv(Reg.RSI), XInstr.IDiv(Reg.R15),
	XInstr.Load8U(Reg.RAX, Reg.RDI, 0), XInstr.Load8U(Reg.R11, Reg.RSP, 16), XInstr.Load8U(Reg.R9, Reg.R12, 7),
	XInstr.Load8UIdx(Reg.RAX, Reg.R8, Reg.RCX, 1, 0), XInstr.Load8UIdx(Reg.R14, Reg.R12, Reg.R13, 4, 32),
	XInstr.Store8(Reg.RDI, 0, Reg.RAX), XInstr.Store8(Reg.RSP, 8, Reg.RSI), XInstr.Store8(Reg.R12, 3, Reg.R15),
	XInstr.Store8Idx(Reg.R8, Reg.RCX, 1, 0, Reg.RDI), XInstr.Store8Idx(Reg.R12, Reg.R13, 2, 5, Reg.R14),
	XInstr.MovqToXmm(Xmm.XMM0, Reg.RAX), XInstr.MovqToXmm(Xmm.XMM7, Reg.R15),
	XInstr.MovqFromXmm(Reg.RAX, Xmm.XMM0), XInstr.MovqFromXmm(Reg.R14, Xmm.XMM6),
	XInstr.Cvtsi2sd(Xmm.XMM2, Reg.RDI), XInstr.Cvtsi2sd(Xmm.XMM5, Reg.R11),
	XInstr.Cvttsd2si(Reg.RAX, Xmm.XMM0), XInstr.Cvttsd2si(Reg.R13, Xmm.XMM4),
	XInstr.Addsd(Xmm.XMM0, Xmm.XMM1), XInstr.Subsd(Xmm.XMM2, Xmm.XMM3),
	XInstr.Mulsd(Xmm.XMM4, Xmm.XMM5), XInstr.Divsd(Xmm.XMM6, Xmm.XMM7),
	XInstr.Sqrtsd(Xmm.XMM0, Xmm.XMM1), XInstr.Ucomisd(Xmm.XMM3, Xmm.XMM2),
	XInstr.MovsdLoad(Xmm.XMM0, Reg.R8, 0), XInstr.MovsdLoad(Xmm.XMM3, Reg.RSP, 16), XInstr.MovsdLoad(Xmm.XMM7, Reg.R12, 8),
	XInstr.MovsdStore(Reg.R8, 0, Xmm.XMM0), XInstr.MovsdStore(Reg.RSP, 16, Xmm.XMM3), XInstr.MovsdStore(Reg.R12, 8, Xmm.XMM7)
])
`
    const res = evalDispDef(src, "all_lens_match")
    expect(ws.classify!(res).tag).toBe("leaf") // true == leaf
  })

  it("2. DivU, Cqo/IDiv, and Load8U/Store8 match eval.disp and native x86-64 silicon identically", () => {
    const src = `
raw open use raw "../prelude.disp"
raw open use raw "../list.disp"
raw open use raw "../wasm/u64.disp"
raw open use raw "../x86/isa.disp"
raw open use raw "../x86/emit.disp"
raw open use raw "../x86/lower.disp"
raw open use raw "../x86/eval.disp"
raw open use raw "xir_dsl.disp"

// Compute ((a /u b) * 1000) + (a %u b)
raw prog_divu := x86_lower_ir(xadd(xmul(xdivu(xv(0), xv(1)), xk(1000)), xmodu(xv(0), xv(1))))
raw bytes_divu := x86_emit(prog_divu)
raw eval_divu := x86_exec(prog_divu, [U64.of_nat(12345), U64.of_nat(67)], [], 500)

// Signed division: (-100) /s 7 = -14, (-100) %s 7 = -2 -> quo + rem = -16
raw prog_divs := x86_lower_ir(xadd(xdivs(xv(0), xv(1)), xmods(xv(0), xv(1))))
raw bytes_divs := x86_emit(prog_divs)
raw eval_divs := x86_exec(prog_divs, [U64.sub(U64.zero, U64.of_nat(100)), U64.of_nat(7)], [], 500)

// Store bytes 0x11, 0x22, 0x33, 0x44 at offsets 0..3, load byte 2 + whole word 0
raw prog_byte := x86_lower_ir(xseq([
	xst8(xk(0), xk(17)),
	xst8(xk(1), xk(34)),
	xst8(xk(2), xk(51)),
	xst8(xk(3), xk(68)),
	xadd(xld8(xk(2)), xld(xk(0)))
]))
raw bytes_byte := x86_emit(prog_byte)
raw eval_byte := x86_exec(prog_byte, [], [U64.zero, U64.zero], 500)
`
    const decls = parseProgram(src, join(ROOT, "lib/bench/._x86_div_probe.disp"), {
      session: ws as unknown as Session<Tree>,
      raw: true,
    })
    const get = (n: string) => {
      const d = decls.find(x => x.kind === "Def" && x.name === n)
      if (!d || d.kind !== "Def") throw new Error(`missing def ${n}`)
      return d.tree as unknown as number
    }

    // Hardware execution via wasm-eval's x86ExecBytes
    const bDivu = ws.x86DecodeDispBytes!(get("bytes_divu"))
    const hwDivu = ws.x86ExecBytes!(bDivu, [12345n, 67n], [])
    const vDivu = BigInt(hwDivu.value)
    expect(vDivu).toBe(BigInt(Math.floor(12345 / 67) * 1000 + (12345 % 67)))

    const bDivs = ws.x86DecodeDispBytes!(get("bytes_divs"))
    const neg100 = BigInt.asUintN(64, -100n)
    const hwDivs = ws.x86ExecBytes!(bDivs, [neg100, 7n], [])
    const vDivs = BigInt(hwDivs.value)
    expect(BigInt.asIntN(64, vDivs)).toBe(-16n)

    const bByte = ws.x86DecodeDispBytes!(get("bytes_byte"))
    const hwByte = ws.x86ExecBytes!(bByte, [], [0n, 0n])
    const vByte = BigInt(hwByte.value)
    const expectedWord = 0x44332211n
    expect(vByte).toBe(expectedWord + 0x33n)
    expect(BigInt(hwByte.memOut[0]!)).toBe(expectedWord)

    // Verify `eval.disp` agrees (Done(val, mem))
    const checkDoneVal = (statusH: number, expected: bigint) => {
      const top = ws.classify!(statusH)
      expect(top.tag).toBe("fork")
      const inner = ws.classify!((top as { right: number }).right)
      expect(inner.tag).toBe("fork")
      const valH = (inner as { left: number }).left
      // Compare against expected U64 via Disp evaluation
      const expH = evalDispDef(`raw open use raw "../prelude.disp"\nraw open use raw "xir_dsl.disp"\nraw v := ${u64BeDisp(expected)}\n`, "v")
      expect(ws.dumpTernary(valH)).toBe(ws.dumpTernary(expH))
    }
    checkDoneVal(get("eval_divu"), vDivu)
    checkDoneVal(get("eval_divs"), vDivs)
    checkDoneVal(get("eval_byte"), vByte)
  })

  it("3. Scalar IEEE-754 F64 SSE2 ops (arith, sqrt, cvt, ucomisd incl. NaN, movsd mem) execute accurately on silicon", () => {
    const src = `
raw open use raw "../prelude.disp"
raw open use raw "../list.disp"
raw open use raw "../x86/isa.disp"
raw open use raw "../x86/emit.disp"
raw open use raw "../x86/lower.disp"
raw open use raw "xir_dsl.disp"

// sqrt((a + b) * (a - b) / 2.0) where a, b are f64 bits in RDI, RSI
raw bytes_fmath := x86_emit(x86_lower_ir(
	xfsqrt(xfdiv(xfmul(xfadd(xv(0), xv(1)), xfsub(xv(0), xv(1))), xi2f(xk(2))))
))

// NaN-safe comparisons: returns (a < b) | ((a <= b) << 1) | ((a == b) << 2)
raw bytes_fcmp := x86_emit(x86_lower_ir(
	xor_(xflt(xv(0), xv(1)), xor_(xshl(xfle(xv(0), xv(1)), xk(1)), xshl(xfeq(xv(0), xv(1)), xk(2))))
))

// MovsdStore + MovsdLoad roundtrip through [R8 + 0]
raw bytes_movsd := x86_emit([
	XInstr.MovqToXmm(Xmm.XMM2, Reg.RDI),
	XInstr.MovsdStore(Reg.R8, 0, Xmm.XMM2),
	XInstr.MovsdLoad(Xmm.XMM5, Reg.R8, 0),
	XInstr.Sqrtsd(Xmm.XMM5, Xmm.XMM5),
	XInstr.MovqFromXmm(Reg.RAX, Xmm.XMM5),
	XInstr.Ret
])
`
    const decls = parseProgram(src, join(ROOT, "lib/bench/._x86_f64_probe.disp"), {
      session: ws as unknown as Session<Tree>,
      raw: true,
    })
    const get = (n: string) => {
      const d = decls.find(x => x.kind === "Def" && x.name === n)
      if (!d || d.kind !== "Def") throw new Error(`missing def ${n}`)
      return ws.x86DecodeDispBytes!(d.tree as unknown as number)
    }

    const hwMath = ws.x86ExecBytes!(get("bytes_fmath"), [f64ToU64(5.0), f64ToU64(3.0)], [])
    expect(u64ToF64(BigInt(hwMath.value))).toBeCloseTo(Math.sqrt(((5.0 + 3.0) * (5.0 - 3.0)) / 2.0), 12) // sqrt(8)

    const bCmp = get("bytes_fcmp")
    expect(BigInt(ws.x86ExecBytes!(bCmp, [f64ToU64(1.5), f64ToU64(2.5)], []).value)).toBe(0b011n) // < and <=
    expect(BigInt(ws.x86ExecBytes!(bCmp, [f64ToU64(2.5), f64ToU64(2.5)], []).value)).toBe(0b110n) // <= and ==
    expect(BigInt(ws.x86ExecBytes!(bCmp, [f64ToU64(3.5), f64ToU64(2.5)], []).value)).toBe(0b000n) // none
    expect(BigInt(ws.x86ExecBytes!(bCmp, [f64ToU64(NaN), f64ToU64(2.5)], []).value)).toBe(0b000n) // NaN: all false!
    expect(BigInt(ws.x86ExecBytes!(bCmp, [f64ToU64(NaN), f64ToU64(NaN)], []).value)).toBe(0b000n) // NaN == NaN is false!

    const hwMovsd = ws.x86ExecBytes!(get("bytes_movsd"), [f64ToU64(81.0)], [0n])
    expect(u64ToF64(BigInt(hwMovsd.value))).toBe(9.0)
    expect(u64ToF64(BigInt(hwMovsd.memOut[0]!))).toBe(81.0)
  })

  it("4. all 7 standalone zero-libc Linux ELF64 .disp benchmarks run and match reference outputs", () => {
    const dir = mkdtempSync("/tmp/disp-x86-ext-test-")
    try {
      // Checked zero-raw helloworld.disp
      const hwPath = join(dir, "helloworld")
      const hwBuilt = buildDispBinary(resolve(ROOT, "lib/bench/helloworld.disp"), {
        outPath: hwPath,
        target: "x86-elf",
        mode: "io",
      })
      expect(hwBuilt.certified).toBe(true)
      const hwRun = spawnSync(hwPath, [], { encoding: "utf8", timeout: 10_000 })
      expect(hwRun.status).toBe(0)
      expect(hwRun.stdout).toBe("Hello world!\n")

      const runXir = (rel: string, defName: string, arg: string) => {
        const abs = resolve(ROOT, rel)
        const decls = parseProgram(readFileSync(abs, "utf8"), abs, { session: ws as unknown as Session<Tree>, raw: true })
        const d = decls.find(x => x.kind === "Def" && x.name === defName)
        if (!d || d.kind !== "Def") throw new Error(`missing def ${defName}`)
        const elf = ws.x86DecodeDispBytes!(d.tree as unknown as number)
        const bin = join(dir, defName)
        writeFileSync(bin, elf)
        chmodSync(bin, 0o755)
        const res = spawnSync(bin, [arg], { maxBuffer: 16 * 1024 * 1024, timeout: 30_000 })
        expect(res.status, `${defName} ${arg} stderr=${res.stderr?.toString()}`).toBe(0)
        return res.stdout
      }

      expect(runXir("lib/bench/sieve_x86.disp", "sieve_x86_elf", "10000").toString("utf8").trim()).toBe("1229")
      expect(runXir("lib/bench/fannkuch_x86.disp", "fannkuch_x86_elf", "7").toString("utf8")).toBe(
        "228\nPfannkuchen(7) = 16\n",
      )
      expect(runXir("lib/bench/pidigits_x86.disp", "pidigits_x86_elf", "30").toString("utf8").trim()).toBe(
        "314159265358979323846264338327",
      )
      const mbOut = runXir("lib/bench/mandelbrot_x86.disp", "mandelbrot_x86_elf", "200")
      expect(mbOut.subarray(0, 11).toString("ascii")).toBe("P4\n200 200\n")
      expect(mbOut.length).toBe(11 + 200 * 25)
      expect(runXir("lib/bench/spectralnorm_x86.disp", "spectralnorm_x86_elf", "100").toString("utf8").trim()).toBe(
        "1.274219991",
      )
      expect(runXir("lib/bench/nbody_x86.disp", "nbody_x86_elf", "1000").toString("utf8")).toBe(
        "-0.169075164\n-0.169087605\n",
      )
    } finally {
      rmSync(dir, { recursive: true, force: true })
    }
  }, 120_000)
})
