// End-to-End Verification Suite for x86-64 Surface Frontend (`lib/x86/surface.disp`),
// AVX2+FMA Encoder/Lowerer (`YMM0..YMM15`), `SYS_read` stdin & `SYS_clone`+`SYS_futex`
// multi-core ELF64 runtimes, and all 5 new CLBG native ELF64 benchmarks.
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { chmodSync, existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { spawnSync } from "node:child_process"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const hasX86 = wasmEvalAvailable() && process.platform === "linux" && process.arch === "x64"
const cpuFlags =
  hasX86 && existsSync("/proc/cpuinfo") ? readFileSync("/proc/cpuinfo", "utf8") : ""
const hasAvx2Fma = hasX86 && /\bavx2\b/.test(cpuFlags) && /\bfma\b/.test(cpuFlags)

function f64ToU64(x: number): bigint {
  const buf = new ArrayBuffer(8)
  new DataView(buf).setFloat64(0, x, true)
  return new DataView(buf).getBigUint64(0, true)
}

function decodeDispU64(ws: WasmEvalSession, h: number, width = 64): bigint {
  const c = ws.classify!(h)
  if (width === 1) return c.tag === "leaf" ? 1n : 0n
  if (c.tag !== "fork") throw new Error(`expected fork in U64 tree, got ${c.tag}`)
  const half = width / 2
  return decodeDispU64(ws, c.left, half) | (decodeDispU64(ws, c.right, half) << BigInt(half))
}

describe.skipIf(!hasX86)("x86-64 Surface Frontend, AVX2+FMA, Parallel/Stdin ELF64, and Full CLBG Suite", () => {
  let ws: WasmEvalSession

  beforeAll(() => {
    ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  })

  afterAll(() => {
    ws?.dispose()
  })

  function evalDispDef(code: string, defName: string): number {
    const file = join(ROOT, "lib/bench/._x86_avx2_probe.disp")
    const decls = parseProgram(code, file, { session: ws as unknown as Session<Tree>, raw: true })
    const d = decls.find(x => x.kind === "Def" && x.name === defName)
    if (!d || d.kind !== "Def") throw new Error(`missing def ${defName}`)
    return d.tree as unknown as number
  }

  function compileAndRun(
    relPath: string,
    defName: string,
    args: string[],
    stdin?: Buffer,
  ): { status: number | null; stdout: Buffer; elfLen: number } {
    const abs = resolve(ROOT, relPath)
    const decls = parseProgram(readFileSync(abs, "utf8"), abs, {
      session: ws as unknown as Session<Tree>,
      raw: true,
    })
    const decl = decls.find(d => d.kind === "Def" && d.name === defName)
    if (!decl || decl.kind !== "Def") throw new Error(`missing ${defName} in ${relPath}`)
    const elf = ws.x86DecodeDispBytes!(decl.tree as unknown as number)
    const tmp = mkdtempSync("/tmp/disp-avx2-test-")
    try {
      const bin = join(tmp, defName)
      writeFileSync(bin, elf)
      chmodSync(bin, 0o755)
      const r = spawnSync(bin, args, { input: stdin, maxBuffer: 64 * 1024 * 1024, timeout: 30_000 })
      return { status: r.status, stdout: r.stdout, elfLen: elf.length }
    } finally {
      rmSync(tmp, { recursive: true, force: true })
    }
  }

  it("1. exact length == emitted-bytes invariant for XMM8..15 SSE2, SIB XMM/YMM, and AVX2+FMA VEX3 ops", () => {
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

raw all_avx_lens_match := check_all([
	XInstr.MovqToXmm(Xmm.XMM12, Reg.R15), XInstr.MovqFromXmm(Reg.R14, Xmm.XMM9),
	XInstr.Addsd(Xmm.XMM8, Xmm.XMM15), XInstr.Mulsd(Xmm.XMM14, Xmm.XMM3),
	XInstr.Sqrtsd(Xmm.XMM11, Xmm.XMM12), XInstr.Ucomisd(Xmm.XMM10, Xmm.XMM13),
	XInstr.MovsdLoad(Xmm.XMM15, Reg.R8, 128), XInstr.MovsdStore(Reg.RSP, 24, Xmm.XMM11),
	x_movsd_reg(Xmm.XMM14, Xmm.XMM5), x_xorpd(Xmm.XMM12, Xmm.XMM12),
	x_movsd_ld_idx(Xmm.XMM10, Reg.R8, Reg.R13, 8, 16), x_movsd_st_idx(Reg.R12, Reg.R14, 8, 0, Xmm.XMM9),
	x_vmovupd_ld(Xmm.XMM15, Reg.R8, 0), x_vmovupd_st(Reg.RSP, 96, Xmm.XMM14),
	x_vmovupd_ld_idx(Xmm.XMM8, Reg.R8, Reg.R11, 8, 32), x_vmovupd_st_idx(Reg.R12, Reg.R13, 8, 64, Xmm.XMM15),
	x_vmovapd(Xmm.XMM13, Xmm.XMM4), x_vaddpd(Xmm.XMM12, Xmm.XMM8, Xmm.XMM15),
	x_vsubpd(Xmm.XMM4, Xmm.XMM9, Xmm.XMM10), x_vmulpd(Xmm.XMM11, Xmm.XMM14, Xmm.XMM2),
	x_vdivpd(Xmm.XMM6, Xmm.XMM7, Xmm.XMM12), x_vsqrtpd(Xmm.XMM15, Xmm.XMM11),
	x_vxorpd(Xmm.XMM9, Xmm.XMM9, Xmm.XMM9),
	x_vfmadd231pd(Xmm.XMM13, Xmm.XMM8, Xmm.XMM15), x_vfnmadd231pd(Xmm.XMM5, Xmm.XMM14, Xmm.XMM10),
	x_vbcast_xmm(Xmm.XMM15, Xmm.XMM6), x_vbcast_mem(Xmm.XMM12, Reg.R8, 64),
	x_vaddpd128(Xmm.XMM0, Xmm.XMM0, Xmm.XMM1), x_vhaddpd(Xmm.XMM0, Xmm.XMM0, Xmm.XMM0),
	x_vcmppd(Xmm.XMM0, Xmm.XMM4, Xmm.XMM15, 2), x_vextractf128(Xmm.XMM1, Xmm.XMM12, 1),
	x_vmovmskpd(Reg.R14, Xmm.XMM11), x_vzeroupper, x_mulu(Reg.R10), x_syscall
])
`
    const res = evalDispDef(src, "all_avx_lens_match")
    expect(ws.classify!(res).tag).toBe("leaf")
  })

  it("2. pure-Disp u64_parse and 128-bit IEEE-754 f64_parse are 0-ULP bit-exact", () => {
    const cases: Array<[string, number]> = [
      ["0.0", 0.0],
      ["-0.0", -0.0],
      ["1.0", 1.0],
      ["-1.5", -1.5],
      ["0.01", 0.01],
      ["365.24", 365.24],
      ["39.47841760435743", 39.47841760435743],
      ["4.8414314424647209e+00", 4.8414314424647209e0],
      ["-1.1603200440274284e+00", -1.1603200440274284e0],
      ["-6.9046001697206302e-05", -6.9046001697206302e-5],
      ["3.029549426680e-01", 0.302954942668],
      ["139968.0", 139968.0],
    ]
    const body = cases
      .map(([lit], idx) => `raw f_${idx} := f64_parse("${lit}")`)
      .join("\n")
    const src = `
raw open use raw "../x86/surface.disp"
raw u_big := u64_parse("11400714819323198485")
${body}
`
    const file = join(ROOT, "lib/bench/._f64_parse_probe.disp")
    const decls = parseProgram(src, file, { session: ws as unknown as Session<Tree>, raw: true })
    const uDecl = decls.find(d => d.kind === "Def" && d.name === "u_big")!
    expect(uDecl.kind === "Def" && decodeDispU64(ws, uDecl.tree as unknown as number)).toBe(
      11400714819323198485n,
    )
    for (let i = 0; i < cases.length; i++) {
      const [lit, expected] = cases[i]!
      const d = decls.find(x => x.kind === "Def" && x.name === `f_${i}`)!
      expect(d.kind === "Def").toBe(true)
      const got = decodeDispU64(ws, (d as { tree: unknown }).tree as number)
      expect(got, `f64_parse("${lit}")`).toBe(f64ToU64(expected))
    }
  })

  it.skipIf(!hasAvx2Fma)("3. AVX2+FMA, elf_stdin, and elf_par multi-core fork-join run natively on Linux x86-64", () => {
    const src = `
raw open use raw "../x86/surface.disp"

raw avx_elf := elf_u64(seq([
	for_(1, k(0), k(4), fst(r1, i2f(add(r1, k(1))))),
	for_(1, k(0), k(4), fst(add(r1, k(4)), i2f(add(r1, k(10))))),
	vset(0, vld(k(0))),
	vset(1, vld(k(4))),
	vset(2, vbcast(f("100.0"))),
	vset(0, vfma(v0, v1, v2)),
	f2i(vhsum(v0))
]), 1)

raw stdin_elf := elf_stdin(seq([
	set(3, k(0)),
	for_(4, k(0), r1, seq([
		set(5, ld8(add(r2, r4))),
		when(band(leu(k(97), r5), leu(r5, k(122))), set(5, sub(r5, k(32)))),
		st8(r3, r5), set(3, add(r3, k(1)))
	])),
	r3
]), 1)

raw par_elf := elf_par(
	seq([when(eq(r0, k(0)), set(0, k(8))), r0]),
	seq([st(add(u("1024"), r1), mul(add(r1, k(1)), k(10))), k(0)]),
	seq([
		set(3, k(0)),
		for_(4, k(0), r1, set(3, add(r3, ld(add(u("1024"), r4))))),
		set(5, k(0)),
		put_u(5, r1, 128, 6, 7), put_b(5, 32), put_u(5, r3, 128, 6, 7), put_nl(5),
		r5
	]),
	1, 8)
`
    const file = join(ROOT, "lib/bench/._rt_probe.disp")
    const decls = parseProgram(src, file, { session: ws as unknown as Session<Tree>, raw: true })
    const tmp = mkdtempSync("/tmp/disp-rt-test-")
    try {
      const runDef = (name: string, args: string[], input?: Buffer) => {
        const d = decls.find(x => x.kind === "Def" && x.name === name)
        if (!d || d.kind !== "Def") throw new Error(`missing ${name}`)
        const bin = join(tmp, name)
        writeFileSync(bin, ws.x86DecodeDispBytes!(d.tree as unknown as number))
        chmodSync(bin, 0o755)
        return spawnSync(bin, args, { input, encoding: "utf8", timeout: 10_000 })
      }
      // (1*10+100)+(2*11+100)+(3*12+100)+(4*13+100) = 520
      const rAvx = runDef("avx_elf", [])
      expect(rAvx.status).toBe(0)
      expect(rAvx.stdout.trim()).toBe("520")

      const rIn = runDef("stdin_elf", [], Buffer.from("hello disp!\n"))
      expect(rIn.status).toBe(0)
      expect(rIn.stdout).toBe("HELLO DISP!\n")

      const rPar = runDef("par_elf", [])
      expect(rPar.status).toBe(0)
      const [ntStr, sumStr] = rPar.stdout.trim().split(" ")
      const nt = Number(ntStr)
      expect(nt).toBeGreaterThanOrEqual(1)
      expect(nt).toBeLessThanOrEqual(8)
      expect(Number(sumStr)).toBe(((nt * (nt + 1)) / 2) * 10)
    } finally {
      rmSync(tmp, { recursive: true, force: true })
    }
  })

  it.skipIf(!hasAvx2Fma)("4. all 5 new CLBG ELF64 binaries (fasta, binarytrees, revcomp, knucleotide, regexredux) produce exact outputs", () => {
    const f1k = compileAndRun("lib/bench/fasta_x86.disp", "fasta_x86_elf", ["1000"])
    expect(f1k.status).toBe(0)
    expect(f1k.stdout.length).toBe(10245)
    expect(f1k.stdout.toString("utf8", 0, 23)).toBe(">ONE Homo sapiens alu\nG")

    const bt = compileAndRun("lib/bench/binarytrees_x86.disp", "binarytrees_x86_elf", ["10"])
    expect(bt.status).toBe(0)
    expect(bt.stdout.toString("utf8")).toBe(
      "stretch tree of depth 11\t check: 4095\n" +
        "1024\t trees of depth 4\t check: 31744\n" +
        "256\t trees of depth 6\t check: 32512\n" +
        "64\t trees of depth 8\t check: 32704\n" +
        "16\t trees of depth 10\t check: 32752\n" +
        "long lived tree of depth 10\t check: 2047\n",
    )

    const rc = compileAndRun("lib/bench/revcomp_x86.disp", "revcomp_x86_elf", [], f1k.stdout)
    expect(rc.status).toBe(0)
    expect(rc.stdout.length).toBe(10245)
    // Reverse-complement is an involution on uppercase-normalized sequences after stripping case differences
    expect(rc.stdout.toString("utf8", 0, 23)).toBe(">ONE Homo sapiens alu\nC")

    const f25k = compileAndRun("lib/bench/fasta_x86.disp", "fasta_x86_elf", ["25000"])
    expect(f25k.status).toBe(0)

    const kn = compileAndRun("lib/bench/knucleotide_x86.disp", "knucleotide_x86_elf", [], f25k.stdout)
    expect(kn.status).toBe(0)
    const knOut = kn.stdout.toString("utf8")
    expect(knOut).toContain("A 30.279\nT 30.113\nG 19.835\nC 19.773\n")
    expect(knOut).toContain("1474\tGGT\n459\tGGTA\n49\tGGTATT\n1\tGGTATTTTAATT\n1\tGGTATTTTAATTTATAGT\n")

    const rr = compileAndRun("lib/bench/regexredux_x86.disp", "regexredux_x86_elf", [], f25k.stdout)
    expect(rr.status).toBe(0)
    const rrOut = rr.stdout.toString("utf8")
    expect(rrOut).toContain("agggtaaa|tttaccct 2\n")
    expect(rrOut).toContain("agg[act]taaa|ttta[agt]cct 27\n")
    expect(rrOut).toContain("\n254245\n250000\n136381\n")
  })
})
