// Comprehensive Phases 1–4 End-to-End Verification Suite for Disp's Native x86-64 Backend.
//
// Phase 1: Expanded x86-64 ISA (9 new instructions) differential semantics (`eval.disp` vs hardware),
//          full multi-function `FO_IR -> x86-64` compiler (`lib/x86/fo_x86.disp`) with `X86TreeCtx`
//          tree-arena ABI executing real Disp stdlib (`Nat`, `raw_util`) and frontend (`cir_to_tree`,
//          `elab_expr_to_tree`, `parse_disp_source`) natively on x86-64 (zero Cranelift/Wasm).
// Phase 2: Standalone Linux ELF64 executable emission (`lib/x86/elf64.disp`) executed directly on Linux,
//          plus real Stage-0 -> Stage-1 -> Stage-2 bit-for-bit native x86-64 self-bootstrap of BOTH
//          `lib/x86/emit.disp` (`x86_emit`) and `lib/x86/fo_x86.disp` (`x86_compile_fo_mod`).
// Phase 3: Hardware cycle harness (`RDPRU` APERF / `RDTSCP`, core pinning, alignment sweep, forked
//          timeout sandbox), weak static cost model (`lib/x86/cost.disp`), peephole/CMOV optimizer
//          (`lib/x86/opt.disp`), and x86 flywheel (`lib/flywheel/x86_flywheel.disp`) speedups on silicon.
// Phase 4: Parameterized OOO pipeline simulator (`lib/x86/sim.disp`), live per-CPU silicon calibration
//          (`src/x86/calibrate.ts`), Kendall-tau / MAPE validation, and `RefinementStore` persistence
//          of `CpuCostModelNode` (`provenance: "empirical"`, strictly separate from `T_0` proof chains).
import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { chmodSync, mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { spawnSync } from "node:child_process"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../src/compile.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { encodePair, encodeStr, treeEq } from "../src/frontend/native_driver.js"
import { autoCompileDispFiles, encodeFoModuleToDisp, type FoModule } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { RefinementStore } from "../src/opt/store.js"
import { calibrateHostCpu, kendallTauB } from "../src/x86/calibrate.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")
const u64 = (n: bigint) => BigInt.asUintN(64, n)

// ---- Compact Disp ternary helpers ----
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
function decStatus(s: string): { status: string; value?: bigint; mem?: bigint[] } {
  const t = parseTernary(s)
  if (t.k !== 2) throw new Error(`unexpected XStatus: ${s}`)
  const tag = decStr(t.l)
  if (tag === "Done" && t.r.k === 2) {
    return { status: "Done", value: decU64(t.r.l), mem: decList(t.r.r).map(w => decU64(w)) }
  }
  return { status: tag }
}
function decodeHandleList(s: WasmEvalSession, h: number): number[] {
  const out: number[] = []
  let cur = h
  while (true) {
    const c = s.classify!(cur)
    if (c.tag === "leaf") break
    if (c.tag !== "fork") throw new Error(`decodeHandleList: unexpected ${c.tag}`)
    out.push(c.left)
    cur = c.right
  }
  return out
}
function encodeNatHandle(s: WasmEvalSession, n: number): number {
  let cur = s.leaf()
  const lf = s.leaf()
  for (let i = 0; i < n; i++) cur = s.fork(lf, cur)
  return cur
}

// ============================================================================
// Phase 1 & 2: Expanded ISA, Native FO_IR Compiler, ELF64, and Self-Bootstrap
// ============================================================================

describe.skipIf(!wasmEvalAvailable())("x86-64 Phases 1–2: Expanded ISA, FO_IR Compiler, ELF64, and Self-Bootstrap", () => {
  let session: WasmEvalSession
  let compileFn: number
  let emitFn: number
  let emitDef: { foModule: FoModule; handle: number }
  let compDef: { foModule: FoModule; handle: number }
  let revDef: { foModule: FoModule; handle: number }

  // Shared bootstrapped Stage-1 native x86-64 compiler + emitter artifacts (zero Cranelift/Wasm!)
  let s0EmitBytes: Uint8Array
  let s1EmitBytes: Uint8Array
  let s2EmitBytes: Uint8Array
  let emitTconsts: number[]
  let s0EmitMs: number
  let s1EmitMs: number

  let s1CompBytes: Uint8Array
  let s2CompBytes: Uint8Array
  let compTconsts: number[]

  function compileViaNativeX86(foMod: FoModule): { bytes: Uint8Array; tconsts: number[]; compileMs: number; emitMs: number } {
    const { modHandle } = encodeFoModuleToDisp(session, foMod)
    const cr = session.x86ExecTreeBytes!(s1CompBytes, compTconsts, [modHandle])
    expect(cr.status).toBe(0)
    const c = session.classify!(cr.valueHandle)
    if (c.tag !== "fork") throw new Error("native x86_compile_fo_mod did not return pair")
    const er = session.x86ExecTreeBytes!(s1EmitBytes, emitTconsts, [c.left])
    expect(er.status).toBe(0)
    return {
      bytes: session.x86DecodeDispBytes!(er.valueHandle),
      tconsts: decodeHandleList(session, c.right),
      compileMs: cr.execNs / 1e6,
      emitMs: er.execNs / 1e6,
    }
  }

  beforeAll(() => {
    session = wasmEvalBackend.createSession()
    if (!session.x86Supported?.()) return

    // Extract FO_IR for `raw_rev`, `x86_emit`, and `x86_compile_fo_mod` BEFORE loading raw Disp modules into `session`.
    const { compiled: rawC } = autoCompileDispFiles(session, [join(ROOT, "lib/raw_util.disp")], {
      raw: true,
      filterNames: new Set(["raw_rev"]),
    })
    revDef = rawC[0]!
    const { compiled: emitC } = autoCompileDispFiles(session, [join(ROOT, "lib/x86/emit.disp")], {
      raw: true,
      filterNames: new Set(["x86_emit"]),
    })
    emitDef = emitC[0]!
    const { compiled: compC } = autoCompileDispFiles(session, [join(ROOT, "lib/x86/fo_x86.disp")], {
      raw: true,
      filterNames: new Set(["x86_compile_fo_mod"]),
    })
    compDef = compC[0]!

    const items = parseProgram(
      [
        `open use raw "${join(ROOT, "lib/x86/emit.disp")}"`,
        `open use raw "${join(ROOT, "lib/x86/fo_x86.disp")}"`,
        `compile_fn := x86_compile_fo_mod`,
        `emit_fn := x86_emit`,
      ].join("\n"),
      join(ROOT, "test", "_x86_p12_boot.disp"),
      { session: session as never },
    ) as unknown as Array<{ kind: string; name: string; tree: number }>
    compileFn = items.find(i => i.kind === "Def" && i.name === "compile_fn")!.tree
    emitFn = items.find(i => i.kind === "Def" && i.name === "emit_fn")!.tree

    // Stage 0 -> Stage 1 -> Stage 2 native x86-64 self-bootstrap of `x86_emit`
    const { modHandle: emitModH } = encodeFoModuleToDisp(session, emitDef.foModule)
    const emitPair = session.apply(compileFn, emitModH)
    const ec = session.classify!(emitPair)
    if (ec.tag !== "fork") throw new Error("expected (instrs, tconsts)")
    const emitInstrsH = ec.left
    emitTconsts = decodeHandleList(session, ec.right)

    const t0 = performance.now()
    s0EmitBytes = session.x86DecodeDispBytes!(session.apply(emitFn, emitInstrsH))
    s0EmitMs = performance.now() - t0

    const t1 = performance.now()
    const r1 = session.x86ExecTreeBytes!(s0EmitBytes, emitTconsts, [emitInstrsH])
    expect(r1.status).toBe(0)
    s1EmitBytes = session.x86DecodeDispBytes!(r1.valueHandle)
    s1EmitMs = performance.now() - t1

    const r2 = session.x86ExecTreeBytes!(s1EmitBytes, emitTconsts, [emitInstrsH])
    expect(r2.status).toBe(0)
    s2EmitBytes = session.x86DecodeDispBytes!(r2.valueHandle)

    // Stage 1 -> Stage 2 native x86-64 self-bootstrap of `x86_compile_fo_mod`
    const { modHandle: compModH } = encodeFoModuleToDisp(session, compDef.foModule)
    const compPair0 = session.apply(compileFn, compModH)
    const cc0 = session.classify!(compPair0)
    if (cc0.tag !== "fork") throw new Error("expected (instrs, tconsts)")
    compTconsts = decodeHandleList(session, cc0.right)
    const compEmit0 = session.x86ExecTreeBytes!(s1EmitBytes, emitTconsts, [cc0.left])
    expect(compEmit0.status).toBe(0)
    s1CompBytes = session.x86DecodeDispBytes!(compEmit0.valueHandle)

    const compRes2 = session.x86ExecTreeBytes!(s1CompBytes, compTconsts, [compModH])
    expect(compRes2.status).toBe(0)
    const cc2 = session.classify!(compRes2.valueHandle)
    if (cc2.tag !== "fork") throw new Error("expected (instrs, tconsts)")
    const compEmit2 = session.x86ExecTreeBytes!(s1EmitBytes, emitTconsts, [cc2.left])
    expect(compEmit2.status).toBe(0)
    s2CompBytes = session.x86DecodeDispBytes!(compEmit2.valueHandle)
  }, 120_000)

  afterAll(() => {
    session?.dispose()
  })

  it("Phase 1a: differential semantics (eval.disp === real x86-64 silicon) for all new ISA instructions", () => {
    if (!session.x86Supported?.()) return
    const src = `
open use raw "${join(ROOT, "lib/prelude.disp")}"
open use raw "${join(ROOT, "lib/list.disp")}"
open use raw "${join(ROOT, "lib/wasm/u64.disp")}"
open use raw "${join(ROOT, "lib/x86/isa.disp")}"
open use raw "${join(ROOT, "lib/x86/eval.disp")}"
open use raw "${join(ROOT, "lib/x86/emit.disp")}"

p_lea := [
  XInstr.Lea(Reg.RAX, Reg.RDI, Reg.RSI, 8, 16),
  XInstr.Lea(Reg.R10, Reg.RDI, Reg.RSP, 8, 5), // RSP index == 0 per Intel SDM Vol. 2
  XInstr.Add(Reg.RAX, Reg.R10),
  XInstr.Ret
]
b_lea := x86_emit(p_lea)

p_cmov_max_u := [
  XInstr.Cmp(Reg.RDI, Reg.RSI),
  XInstr.MovReg(Reg.RAX, Reg.RDI),
  XInstr.CMov(Cond.B, Reg.RAX, Reg.RSI),
  XInstr.Ret
]
b_cmov_max_u := x86_emit(p_cmov_max_u)

p_cmov_min_s := [
  XInstr.Cmp(Reg.RDI, Reg.RSI),
  XInstr.MovReg(Reg.RAX, Reg.RDI),
  XInstr.CMov(Cond.G, Reg.RAX, Reg.RSI),
  XInstr.Ret
]
b_cmov_min_s := x86_emit(p_cmov_min_s)

p_idx_rw := [
  XInstr.LoadIdx(Reg.RAX, Reg.R8, Reg.RDI, 8, 0),
  XInstr.Add(Reg.RAX, Reg.RSI),
  XInstr.StoreIdx(Reg.R8, Reg.RDX, 8, 0, Reg.RAX),
  XInstr.Ret
]
b_idx_rw := x86_emit(p_idx_rw)

p_imm32 := [
  XInstr.MovReg(Reg.RAX, Reg.RDI),
  XInstr.AndImm32(Reg.RAX, 15),
  XInstr.TestImm32(Reg.RSI, 1),
  XInstr.MovImm(Reg.R10, U64.of_nat(100)),
  XInstr.CMov(Cond.NE, Reg.RAX, Reg.R10),
  XInstr.CmpImm32(Reg.RDX, 7),
  XInstr.MovImm(Reg.R11, U64.of_nat(200)),
  XInstr.CMov(Cond.E, Reg.RAX, Reg.R11),
  XInstr.Ret
]
b_imm32 := x86_emit(p_imm32)

run_x86 := {prog} => {args} => {mem} => {fuel} => x86_exec(prog, args, mem, fuel)
`
    const items = parseProgram(src, join(ROOT, "test", "_x86_p1a_diff.disp"), {
      session: session as never,
    }) as unknown as Array<{ kind: string; name: string; tree: number }>
    const defs = new Map(items.filter(i => i.kind === "Def").map(i => [i.name, i.tree]))
    const runX86 = defs.get("run_x86")!

    const check = (key: string, args: bigint[], mem: bigint[], expected: bigint, expectedMem?: bigint[]) => {
      const aH = session.loadTernary(tList(args.map(tU64)))
      const mH = session.loadTernary(tList(mem.map(tU64)))
      const fH = session.loadTernary(tNat(64))
      let cur = session.apply(runX86, defs.get(`p_${key}`)!)
      cur = session.apply(cur, aH)
      cur = session.apply(cur, mH)
      cur = session.apply(cur, fH)
      const model = decStatus(session.dumpTernary(cur))
      expect(model.status).toBe("Done")
      expect(model.value).toBe(expected)

      const hw = session.x86ExecDispBytes!(defs.get(`b_${key}`)!, args, mem, 1)
      expect(BigInt(hw.value)).toBe(expected)
      if (expectedMem) {
        expect(model.mem).toEqual(expectedMem)
        expect(hw.memOut.map(BigInt)).toEqual(expectedMem)
      }
    }

    // Lea: (10 + 3*8 + 16) + (10 + 5) = 50 + 15 = 65
    check("lea", [10n, 3n], [], 65n)
    check("lea", [u64(-4n), 100n], [], u64((u64(-4n) + 800n + 16n) + (u64(-4n) + 5n)))
    // CMov unsigned & signed
    check("cmov_max_u", [7n, 99n], [], 99n)
    check("cmov_max_u", [u64(-1n), 99n], [], u64(-1n))
    check("cmov_min_s", [u64(-5n), 3n], [], u64(-5n))
    check("cmov_min_s", [12n, u64(-2n)], [], u64(-2n))
    // LoadIdx + StoreIdx
    check("idx_rw", [2n, 15n, 0n], [10n, 20n, 30n, 40n], 45n, [45n, 20n, 30n, 40n])
    // AndImm32 + TestImm32 + CmpImm32
    check("imm32", [0x123an, 0n, 5n], [], 10n)    // 0x123a & 15 = 10, rsi even, rdx != 7
    check("imm32", [0x123an, 3n, 5n], [], 100n)   // rsi odd -> 100
    check("imm32", [0x123an, 0n, 7n], [], 200n)   // rdx == 7 -> 200
  })

  it("Phase 1b: compiles and executes real Disp stdlib (Nat, List) natively on x86-64 (zero Cranelift/Wasm)", () => {
    if (!session.x86Supported?.()) return
    const { compiled: natC } = autoCompileDispFiles(session, [join(ROOT, "lib/nat.disp")], {
      raw: true,
      filterNames: new Set(["Nat.add", "Nat.mul"]),
    })
    const natAdd = natC.find(d => d.name === "Nat.add")!
    const natMul = natC.find(d => d.name === "Nat.mul")!
    expect(natAdd).toBeDefined()
    expect(natMul).toBeDefined()

    const addBin = compileViaNativeX86(natAdd.foModule)
    const mulBin = compileViaNativeX86(natMul.foModule)
    const n7 = encodeNatHandle(session, 7)
    const n11 = encodeNatHandle(session, 11)
    const addRes = session.x86ExecTreeBytes!(addBin.bytes, addBin.tconsts, [n7, n11])
    expect(addRes.status).toBe(0)
    expect(treeEq(session as never, addRes.valueHandle as never, encodeNatHandle(session, 18) as never)).toBe(true)

    const mulRes = session.x86ExecTreeBytes!(mulBin.bytes, mulBin.tconsts, [n7, n11])
    expect(mulRes.status).toBe(0)
    expect(treeEq(session as never, mulRes.valueHandle as never, encodeNatHandle(session, 77) as never)).toBe(true)

    const revBin = compileViaNativeX86(revDef.foModule)
    const xs = session.fork(encodeNatHandle(session, 1), session.fork(encodeNatHandle(session, 2), session.fork(encodeNatHandle(session, 3), session.leaf())))
    const revDisp = session.apply(revDef.handle, xs)
    const revX86 = session.x86ExecTreeBytes!(revBin.bytes, revBin.tconsts, [xs])
    expect(revX86.status).toBe(0)
    expect(treeEq(session as never, revDisp as never, revX86.valueHandle as never)).toBe(true)
  }, 60_000)

  it("Phase 1c: compiles and executes real Disp frontend (cir_to_tree, elab_expr_to_tree, parse_disp_source) natively on x86-64", () => {
    if (!session.x86Supported?.()) return
    // 1. cir_to_tree (lib/frontend/cir.disp)
    const { compiled: cirC } = autoCompileDispFiles(session, [join(ROOT, "lib/frontend/cir.disp")], {
      raw: true,
      filterNames: new Set(["cir_to_tree"]),
    })
    const cirDef = cirC[0]!
    const cirBin = compileViaNativeX86(cirDef.foModule)
    const cirLit = encodePair(session as never, encodeStr(session as never, "CLit"), session.stem(session.leaf()) as never) as unknown as number
    const cirDisp = session.apply(cirDef.handle, cirLit)
    const cirX86 = session.x86ExecTreeBytes!(cirBin.bytes, cirBin.tconsts, [cirLit])
    expect(cirX86.status).toBe(0)
    expect(treeEq(session as never, cirDisp as never, cirX86.valueHandle as never)).toBe(true)

    // 2. elab_expr_to_tree (lib/frontend/expr.disp — 39 FO fns, ~140 KB native x86-64)
    const { compiled: elabC } = autoCompileDispFiles(session, [join(ROOT, "lib/frontend/expr.disp")], {
      raw: true,
      filterNames: new Set(["elab_expr_to_tree"]),
    })
    const elabDef = elabC[0]!
    const elabBin = compileViaNativeX86(elabDef.foModule)
    expect(elabBin.bytes.length).toBeGreaterThan(50_000)
    const nil = session.leaf()
    const eTree = encodePair(session as never, encodeStr(session as never, "ETree"), session.leaf() as never) as unknown as number
    const elabDisp = session.apply(session.apply(elabDef.handle, nil), eTree)
    const elabX86 = session.x86ExecTreeBytes!(elabBin.bytes, elabBin.tconsts, [nil, eTree])
    expect(elabX86.status).toBe(0)
    expect(treeEq(session as never, elabDisp as never, elabX86.valueHandle as never)).toBe(true)

    // 3. parse_disp_source (lib/frontend/parse.disp — 136 FO fns, ~509 KB native x86-64)
    const { compiled: parseC } = autoCompileDispFiles(session, [join(ROOT, "lib/frontend/parse.disp")], {
      raw: true,
      filterNames: new Set(["parse_disp_source"]),
    })
    const parseDef = parseC[0]!
    const parseBin = compileViaNativeX86(parseDef.foModule)
    expect(parseBin.bytes.length).toBeGreaterThan(200_000)
    const srcH = encodeStr(session as never, "id := {x} => x\nadd1 := {n} => succ(n)\n") as unknown as number
    const parseDisp = session.apply(parseDef.handle, srcH)
    const parseX86 = session.x86ExecTreeBytes!(parseBin.bytes, parseBin.tconsts, [srcH])
    expect(parseX86.status).toBe(0)
    expect(treeEq(session as never, parseDisp as never, parseX86.valueHandle as never)).toBe(true)
  }, 120_000)

  it("Phase 2a: emits standalone Linux x86-64 ELF64 executables via lib/x86/elf64.disp and runs them directly on Linux", () => {
    if (!session.x86Supported?.() || process.platform !== "linux") return
    const src = `
open use raw "${join(ROOT, "lib/prelude.disp")}"
open use raw "${join(ROOT, "lib/list.disp")}"
open use raw "${join(ROOT, "lib/wasm/u64.disp")}"
open use raw "${join(ROOT, "lib/x86/isa.disp")}"
open use raw "${join(ROOT, "lib/x86/elf64.disp")}"

elf_mul42 := x86_emit_elf64_prog([
  XInstr.MovImm(Reg.RAX, U64.of_nat(6)),
  XInstr.MovImm(Reg.RDI, U64.of_nat(7)),
  XInstr.IMul(Reg.RAX, Reg.RDI),
  XInstr.Ret
])

// Iterative fib(10) = 55: rax=0, rdx=1, rcx=10; loop: r10=rax+rdx; rax=rdx; rdx=r10; sub rcx,1; jnz loop; ret
elf_fib10 := x86_emit_elf64_prog([
  XInstr.Xor(Reg.RAX, Reg.RAX),
  XInstr.MovImm(Reg.RDX, U64.one),
  XInstr.MovImm(Reg.RCX, U64.of_nat(10)),
  XInstr.Lea(Reg.R10, Reg.RAX, Reg.RDX, 1, 0),
  XInstr.MovReg(Reg.RAX, Reg.RDX),
  XInstr.MovReg(Reg.RDX, Reg.R10),
  XInstr.SubImm32(Reg.RCX, 1),
  XInstr.Jcc(Cond.NE, 3),
  XInstr.Ret
])
`
    const items = parseProgram(src, join(ROOT, "test", "_x86_p2a_elf.disp"), {
      session: session as never,
    }) as unknown as Array<{ kind: string; name: string; tree: number }>
    const defs = new Map(items.filter(i => i.kind === "Def").map(i => [i.name, i.tree]))

    const tmpDir = mkdtempSync("/tmp/disp-elf64-")
    try {
      const runElf = (name: string, expectedExit: number) => {
        const bytes = session.x86DecodeDispBytes!(defs.get(name)!)
        // Check ELF64 magic 0x7f 'E' 'L' 'F'
        expect(Array.from(bytes.slice(0, 4))).toEqual([0x7f, 0x45, 0x4c, 0x46])
        const binPath = join(tmpDir, name)
        writeFileSync(binPath, bytes)
        chmodSync(binPath, 0o755)
        const r = spawnSync(binPath)
        expect(r.error).toBeUndefined()
        expect(r.signal).toBeNull()
        expect(r.status).toBe(expectedExit)
      }
      runElf("elf_mul42", 42)
      runElf("elf_fib10", 55)
    } finally {
      rmSync(tmpDir, { recursive: true, force: true })
    }
  })

  it("Phase 2b: Stage-0 === Stage-1 === Stage-2 native x86-64 self-bootstrap fixpoint for both x86_emit and x86_compile_fo_mod", () => {
    if (!session.x86Supported?.()) return
    // 1. x86_emit (47 FO fns, ~100 KB native x86-64): Stage-0 === Stage-1 === Stage-2 bit-for-bit!
    expect(s0EmitBytes.length).toBeGreaterThan(60_000)
    expect(Buffer.from(s0EmitBytes).equals(s1EmitBytes)).toBe(true)
    expect(Buffer.from(s1EmitBytes).equals(s2EmitBytes)).toBe(true)
    // Native Stage-1 x86-64 execution beats interpreted Disp Stage-0 dramatically (> 4x speedup)
    expect(s0EmitMs / Math.max(1, s1EmitMs)).toBeGreaterThan(4)

    // 2. x86_compile_fo_mod (48 FO fns, ~167 KB native x86-64): Stage-1 === Stage-2 full self-compile bit-for-bit!
    expect(s1CompBytes.length).toBeGreaterThan(100_000)
    expect(Buffer.from(s1CompBytes).equals(s2CompBytes)).toBe(true)
  })
})

// ============================================================================
// Phase 3 & 4: Cycle Harness, Optimizer, Flywheel, OOO Sim & Per-CPU Calibration
// ============================================================================

describe.skipIf(!wasmEvalAvailable())("x86-64 Phases 3–4: Cycle Harness, Optimizer, Flywheel, OOO Simulator, and Calibration", () => {
  let session: WasmEvalSession

  beforeAll(() => {
    session = wasmEvalBackend.createSession()
  })

  afterAll(() => {
    session?.dispose()
  })

  it("Phase 3a: hardware cycle harness (CPUID, RDPRU/RDTSCP, alignment sweep, and forked timeout sandbox)", () => {
    if (!session.x86Supported?.()) return
    const cpu = session.x86CpuInfo!()
    expect(cpu.supported).toBe(true)
    expect(cpu.vendor.length).toBeGreaterThan(0)
    expect(cpu.cpuId).toContain(":f")
    expect(["rdpru_aperf", "rdtscp", "rdtsc"]).toContain(cpu.counterKind)

    // Tight counting loop: xor rax,rax; mov rcx,rdi; loop: add rax,1; sub rcx,1; jnz loop; ret
    const loopCode = new Uint8Array([
      0x48, 0x31, 0xc0,
      0x48, 0x89, 0xf9,
      0x48, 0x83, 0xc0, 0x01,
      0x48, 0x83, 0xe9, 0x01,
      0x75, 0xf6,
      0xc3,
    ])
    const opts = { warmup: 16, samples: 15, innerReps: 4, alignOffsets: [0, 8, 16, 24] }
    // Pre-warm the vCPU out of idle P-state before timing under constant-rate RDTSCP on cloud VMs,
    // and compare a 10x iteration ratio (400 vs 4000) so DVFS frequency shifts cannot invert scaling.
    session.x86BenchCycles!(loopCode, [4000n], [], { warmup: 32, samples: 4, innerReps: 4, alignOffsets: [0] })
    const b400 = session.x86BenchCycles!(loopCode, [400n], [], opts)
    const b4000 = session.x86BenchCycles!(loopCode, [4000n], [], opts)
    expect(BigInt(b400.value)).toBe(400n)
    expect(BigInt(b4000.value)).toBe(4000n)
    expect(b400.alignMedians.length).toBe(4)
    expect(b400.samplesCollected).toBe(60)
    expect(b4000.netCycles).toBeGreaterThan(b400.netCycles * 3.0)

    // Sandboxed infinite loop (`jmp $` = 0xeb 0xfe) must terminate cleanly with a timeout error
    const infLoop = new Uint8Array([0xeb, 0xfe])
    expect(() =>
      session.x86BenchCycles!(infLoop, [], [], {
        warmup: 1,
        samples: 1,
        alignOffsets: [0],
        pinCore: -1,
        sandboxTimeoutMs: 80,
      }),
    ).toThrow(/timeout/i)
  })

  it("Phase 3b: pure-Disp x86 optimizer + flywheel reduces code size and speeds up real silicon cycles", () => {
    if (!session.x86Supported?.()) return
    const src = `
open use raw "${join(ROOT, "lib/prelude.disp")}"
open use raw "${join(ROOT, "lib/list.disp")}"
open use raw "${join(ROOT, "lib/wasm/u64.disp")}"
open use raw "${join(ROOT, "lib/x86/isa.disp")}"
open use raw "${join(ROOT, "lib/x86/eval.disp")}"
open use raw "${join(ROOT, "lib/x86/emit.disp")}"
open use raw "${join(ROOT, "lib/x86/lower.disp")}"
open use raw "${join(ROOT, "lib/x86/cost.disp")}"
open use raw "${join(ROOT, "lib/x86/opt.disp")}"
open use raw "${join(ROOT, "lib/x86/sim.disp")}"
open use raw "${join(ROOT, "lib/flywheel/x86_flywheel.disp")}"

ir_max_u := XIr.If(XIr.Bin(XBinOp.LtU, XIr.Var(0), XIr.Var(1)), XIr.Var(1), XIr.Var(0))
ir_fib := XIr.If(
  XIr.Bin(XBinOp.Eq, XIr.Var(0), XIr.Const(U64.zero)),
  XIr.Var(1),
  XIr.TailCall([
    XIr.Bin(XBinOp.Sub, XIr.Var(0), XIr.Const(U64.one)),
    XIr.Var(2),
    XIr.Bin(XBinOp.Add, XIr.Var(1), XIr.Var(2))
  ])
)

p_max_base := x86_lower_ir(ir_max_u)
fw_max := x86_flywheel_search(X86CostTable.default_v0, p_max_base, [U64.of_nat(7), U64.of_nat(42)], [], 100)
p_max_opt := fw_max.snd.snd.snd.snd
b_max_base := x86_emit(p_max_base)
b_max_opt := x86_emit(p_max_opt)

p_fib_base := x86_lower_ir(ir_fib)
fw_fib := x86_flywheel_search_sim(X86CpuModel.zen3_prior, p_fib_base, [U64.of_nat(8), U64.zero, U64.one], [], 400)
p_fib_opt := fw_fib.snd.snd.snd.snd
b_fib_base := x86_emit(p_fib_base)
b_fib_opt := x86_emit(p_fib_opt)
`
    const items = parseProgram(src, join(ROOT, "test", "_x86_p3b_fw.disp"), {
      session: session as never,
    }) as unknown as Array<{ kind: string; name: string; tree: number }>
    const defs = new Map(items.filter(i => i.kind === "Def").map(i => [i.name, i.tree]))

    const bMaxBase = session.x86DecodeDispBytes!(defs.get("b_max_base")!)
    const bMaxOpt = session.x86DecodeDispBytes!(defs.get("b_max_opt")!)
    expect(bMaxOpt.length).toBeLessThan(bMaxBase.length)
    expect(BigInt(session.x86ExecBytes!(bMaxOpt, [7n, 42n], []).value)).toBe(42n)
    expect(BigInt(session.x86ExecBytes!(bMaxOpt, [99n, 12n], []).value)).toBe(99n)

    const bFibBase = session.x86DecodeDispBytes!(defs.get("b_fib_base")!)
    const bFibOpt = session.x86DecodeDispBytes!(defs.get("b_fib_opt")!)
    expect(bFibOpt.length).toBeLessThan(bFibBase.length)

    // Measure hardware cycles on real silicon for deep fib(120) loop: optimized beats baseline!
    const bOpts = { warmup: 24, samples: 21, innerReps: 4, alignOffsets: [0, 16] }
    const mBase = session.x86BenchCycles!(bFibBase, [120n, 0n, 1n], [], bOpts)
    const mOpt = session.x86BenchCycles!(bFibOpt, [120n, 0n, 1n], [], bOpts)
    expect(mOpt.value).toBe(mBase.value)
    expect(mOpt.netCycles).toBeLessThan(mBase.netCycles)
  })

  it("Phase 4: live per-CPU silicon calibration, OOO simulator Kendall-tau validation, and empirical RefinementStore persistence", () => {
    if (!session.x86Supported?.()) return
    expect(kendallTauB([1, 2, 3, 4], [10, 20, 30, 40])).toBeCloseTo(1.0, 5)
    expect(kendallTauB([4, 3, 2, 1], [10, 20, 30, 40])).toBeCloseTo(-1.0, 5)

    const tmpStoreDir = mkdtempSync("/tmp/disp-x86-store-")
    try {
      const store = new RefinementStore(tmpStoreDir)
      const report = calibrateHostCpu(session, { store })

      // Physical silicon sanity checks (hold across AMD Zen & Intel Core/Xeon x86-64 CPUs)
      expect(report.rawProbes.lat_imul!).toBeGreaterThan(report.rawProbes.lat_alu! * 2.0)
      expect(report.rawProbes.lat_load!).toBeGreaterThan(report.rawProbes.lat_alu! * 2.0)
      expect(report.classes.imul!.lat).toBeGreaterThanOrEqual(3)
      expect(report.classes.load!.lat).toBeGreaterThanOrEqual(3)

      // Calibrated OOO simulator (`lib/x86/sim.disp`) rank correlation & MAPE vs measured silicon cycles
      expect(report.validation.kendallTau).toBeGreaterThanOrEqual(0.80)
      expect(report.validation.kendallTau).toBeGreaterThan(report.validation.instrCountKendallTau)
      expect(report.validation.simMape).toBeLessThan(0.22)
      expect(report.validation.simMape).toBeLessThanOrEqual(report.validation.v0Mape + 0.02)

      // Empirical graph-store persistence keyed by (cpuId, modelHash), strictly separate from T_0 proof chains
      expect(report.storedNode).toBeDefined()
      expect(report.storedNode!.provenance).toBe("empirical")
      expect(report.storedNode!.cpuId).toBe(report.cpu.cpuId)

      const reloadedStore = new RefinementStore(tmpStoreDir)
      const byCpu = reloadedStore.getCpuCostModel(report.cpu.cpuId)
      const byExact = reloadedStore.getCpuCostModel(report.cpu.cpuId, report.storedNode!.modelHash)
      expect(byCpu).toEqual(report.storedNode)
      expect(byExact).toEqual(report.storedNode)
      expect(reloadedStore.listCpuCostModels(report.cpu.cpuId).length).toBe(1)

      // Strict trust-chain boundary: storing an empirical CPU model creates ZERO `proved_by` edges!
      expect(reloadedStore.graph.allEdges({ status: "proved_by" }).length).toBe(0)
    } finally {
      rmSync(tmpStoreDir, { recursive: true, force: true })
    }
  }, 60_000)
})
