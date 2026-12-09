/// Phase 4 Automated Per-CPU Microarchitectural Calibration & Validation (`src/x86/calibrate.ts`).
///
/// Generates real x86-64 microbenchmark kernels via Disp's `lib/x86/emit.disp`, measures host
/// silicon cycle counts via `session.x86BenchCycles` (`RDPRU` APERF / `RDTSCP` + alignment sweep),
/// fits an `X86CpuModel` for `lib/x86/sim.disp`, validates Kendall-tau rank correlation against
/// real hardware on diverse hot loops, and optionally persists the calibrated model to
/// `RefinementStore` with explicit `provenance: "empirical"`.

import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../compile.js"
import type { WasmEvalSession, X86BenchOpts, X86CpuInfo } from "../eval/wasm-eval.js"
import type { CpuClassCost, CpuCostModelNode } from "../graph/types.js"
import type { RefinementStore } from "../opt/store.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..", "..")

export interface CalibrateOpts {
  /** Loop iterations per microbenchmark kernel (default `160`). */
  loopIters?: number
  /** Warmup invocations per benchmark (default `16`). */
  warmup?: number
  /** Samples per alignment offset (default `15`). */
  samples?: number
  /** Alignment offsets in bytes `0..31` (default `[0, 16]`). */
  alignOffsets?: number[]
  /** Optional `RefinementStore` to persist the calibrated `CpuCostModelNode`. */
  store?: RefinementStore
  /** Optional sandbox timeout in ms for benchmark execution (default `0` = in-process). */
  sandboxTimeoutMs?: number
}

export interface ValidationKernelResult {
  name: string
  measuredCyclesPerIter: number
  simCyclesPerIter: number
  v0StaticCyclesPerIter: number
  instrCount: number
}

export interface CalibrationReport {
  cpu: X86CpuInfo
  issueWidth: number
  retireWidth: number
  robSize: number
  zeroIdiom: boolean
  macroFusion: boolean
  classes: Record<string, CpuClassCost>
  rawProbes: Record<string, number>
  dispModelExpr: string
  validation: {
    kendallTau: number
    v0KendallTau: number
    instrCountKendallTau: number
    simMape: number
    v0Mape: number
    kernels: ValidationKernelResult[]
  }
  storedNode?: CpuCostModelNode
}

/// Exact Kendall's tau-b rank correlation coefficient (`[-1, +1]`, handles ties cleanly).
export function kendallTauB(predicted: readonly number[], measured: readonly number[]): number {
  const n = Math.min(predicted.length, measured.length)
  if (n < 2) return 0
  let concordant = 0
  let discordant = 0
  let tiesPred = 0
  let tiesMeas = 0
  for (let i = 0; i < n; i++) {
    for (let j = i + 1; j < n; j++) {
      const dp = predicted[i]! - predicted[j]!
      const dm = measured[i]! - measured[j]!
      const pZero = Math.abs(dp) <= 1e-9
      const mZero = Math.abs(dm) <= 1e-9
      if (pZero && mZero) continue
      if (pZero) {
        tiesPred++
      } else if (mZero) {
        tiesMeas++
      } else if (dp * dm > 0) {
        concordant++
      } else {
        discordant++
      }
    }
  }
  const denom = Math.sqrt((concordant + discordant + tiesPred) * (concordant + discordant + tiesMeas))
  return denom === 0 ? 0 : (concordant - discordant) / denom
}

/// Decode a Disp unary `Nat` tree handle directly via `session.classify`.
function decodeNatHandle(session: WasmEvalSession, h: number): number {
  let n = 0
  let cur = h
  while (true) {
    const c = session.classify!(cur)
    if (c.tag === "leaf") return n
    if (c.tag === "fork") {
      n++
      cur = c.right
      continue
    }
    throw new Error(`decodeNatHandle: unexpected node tag ${c.tag}`)
  }
}

/// Build a 7-bit execution port mask (`lib/x86/sim.disp` convention: ALU0..3 = 1,2,4,8; AGU0..1 = 16,32; Store = 64).
function aluPortMaskFromCount(ports: number, preferPort1 = false): number {
  const p = Math.max(1, Math.min(4, Math.round(ports)))
  if (p === 1) return preferPort1 ? 2 : 1
  if (p === 2) return 5 // ALU0 | ALU2
  if (p === 3) return 7 // ALU0 | ALU1 | ALU2
  return 15 // ALU0 | ALU1 | ALU2 | ALU3
}

/// Render calibrated parameters as a valid Disp `X86CpuModel.new(...)` expression for `lib/x86/sim.disp`.
export function buildDispCpuModelExpr(params: {
  issueWidth: number
  retireWidth: number
  robSize: number
  macroFusion: boolean
  zeroIdiom: boolean
  classes: Record<string, CpuClassCost>
}): string {
  const spec = (k: string, dLat: number, dUops: number, dMask: number): string => {
    const c = params.classes[k]
    const lat = c ? Math.max(0, Math.round(c.lat)) : dLat
    const uops = c ? Math.max(1, Math.round(c.uops)) : dUops
    const mask = c ? Math.max(1, Math.round(c.portMask)) : dMask
    return `X86OpSpec.new(${lat}, ${uops}, ${mask})`
  }
  return [
    `X86CpuModel.new(`,
    `  ${Math.max(1, Math.round(params.issueWidth))},`,
    `  ${Math.max(1, Math.round(params.retireWidth))},`,
    `  ${Math.max(16, Math.round(params.robSize))},`,
    `  ${params.macroFusion ? "true" : "false"},`,
    `  ${params.zeroIdiom ? "true" : "false"},`,
    `  ${spec("alu", 1, 1, 15)},`,
    `  ${spec("imul", 3, 1, 2)},`,
    `  ${spec("shift", 1, 1, 9)},`,
    `  ${spec("lea", 1, 1, 5)},`,
    `  ${spec("cmov", 1, 1, 15)},`,
    `  ${spec("load", 4, 1, 48)},`,
    `  ${spec("store", 1, 1, 64)},`,
    `  ${spec("branch", 1, 1, 9)},`,
    `  ${spec("push_pop", 2, 2, 112)}`,
    `)`,
  ].join("\n")
}

/// Generate a Disp source program defining all Phase 4 calibration microbenchmark byte buffers
/// (`b_<name> := x86_emit(...)`) using ONLY `lib/x86/{isa,emit}.disp`.
function buildProbeProgramSource(): string {
  const rep = (instr: string, n: number): string => Array.from({ length: n }, () => instr).join(", ")
  // Loop wrapper: rdi = 1 (or seed), rsi = 2, rcx = loop_iters (arg3), r8 = mem_ptr
  // Pre-loop sets RAX=1, RDX=2, R10=3, R11=4, Cmp(RDI, RSI) so ZF=0 (NE true).
  const wrapLoop = (name: string, bodyInstrs: string[], loopStartIdx = 5, zeroRax = false): string => {
    const prologue = [
      zeroRax ? `XInstr.Xor(Reg.RAX, Reg.RAX)` : `XInstr.MovReg(Reg.RAX, Reg.RDI)`,
      `XInstr.MovReg(Reg.RDX, Reg.RSI)`,
      `XInstr.MovReg(Reg.R10, Reg.RDI)`,
      `XInstr.MovReg(Reg.R11, Reg.RSI)`,
      `XInstr.Cmp(Reg.RDI, Reg.RSI)`,
    ]
    const tail = [
      `XInstr.SubImm32(Reg.RCX, 1)`,
      `XInstr.Jcc(Cond.NE, ${loopStartIdx})`,
      `XInstr.Add(Reg.RAX, Reg.RDX)`,
      `XInstr.Add(Reg.RAX, Reg.R10)`,
      `XInstr.Add(Reg.RAX, Reg.R11)`,
      `XInstr.Ret`,
    ]
    const all = [...prologue, ...bodyInstrs, ...tail]
    return `b_${name} := x86_emit([${all.join(", ")}])`
  }

  // Note: for CMov probes we must re-establish ZF=0 after SubImm32(RCX, 1) — wait:
  // `SubImm32(RCX, 1)` leaves ZF=0 on every taken iteration (when RCX != 0 after sub)!
  // So `Cond.NE` is ALWAYS true inside the loop body without needing an extra `Cmp`!

  const latAlu = Array.from({ length: 32 }, () => `XInstr.Add(Reg.RAX, Reg.RAX)`)
  const latImul = Array.from({ length: 32 }, () => `XInstr.IMul(Reg.RAX, Reg.RDI)`)
  const latShift = Array.from({ length: 32 }, () => `XInstr.ShlImm(Reg.RAX, 1)`)
  const latLea = Array.from({ length: 32 }, () => `XInstr.Lea(Reg.RAX, Reg.RAX, Reg.RDI, 1, 0)`)
  const latCmov = Array.from({ length: 16 }, () => `XInstr.CMov(Cond.NE, Reg.RAX, Reg.RDX), XInstr.CMov(Cond.NE, Reg.RDX, Reg.RAX)`)
  // Pointer-chase load chain: RAX initialized to 0 ONCE in prologue; mem[0] == 0 keeps cross-iteration chain unbroken
  const latLoad = Array.from({ length: 32 }, () => `XInstr.LoadIdx(Reg.RAX, Reg.R8, Reg.RAX, 8, 0)`)
  const latPushPop = Array.from({ length: 16 }, () => `XInstr.Push(Reg.RAX), XInstr.Pop(Reg.RAX)`)

  // Parallel throughput probes (4-way independent registers: RAX, RDX, R10, R11; 6-way adds R9 & RSI)
  const tpAlu6 = Array.from({ length: 6 }, () =>
    [
      `XInstr.Add(Reg.RAX, Reg.RDI)`,
      `XInstr.Add(Reg.RDX, Reg.RDI)`,
      `XInstr.Add(Reg.R10, Reg.RDI)`,
      `XInstr.Add(Reg.R11, Reg.RDI)`,
      `XInstr.Add(Reg.R9, Reg.RDI)`,
      `XInstr.Add(Reg.RSI, Reg.RDI)`,
    ].join(", "),
  )
  const tpImul4 = Array.from({ length: 8 }, () =>
    [
      `XInstr.IMul(Reg.RAX, Reg.RDI)`,
      `XInstr.IMul(Reg.RDX, Reg.RDI)`,
      `XInstr.IMul(Reg.R10, Reg.RDI)`,
      `XInstr.IMul(Reg.R11, Reg.RDI)`,
    ].join(", "),
  )
  const tpShift4 = Array.from({ length: 8 }, () =>
    [
      `XInstr.ShlImm(Reg.RAX, 1)`,
      `XInstr.ShlImm(Reg.RDX, 1)`,
      `XInstr.ShlImm(Reg.R10, 1)`,
      `XInstr.ShlImm(Reg.R11, 1)`,
    ].join(", "),
  )
  const tpLea4 = Array.from({ length: 8 }, () =>
    [
      `XInstr.Lea(Reg.RAX, Reg.RAX, Reg.RDI, 1, 0)`,
      `XInstr.Lea(Reg.RDX, Reg.RDX, Reg.RDI, 1, 0)`,
      `XInstr.Lea(Reg.R10, Reg.R10, Reg.RDI, 1, 0)`,
      `XInstr.Lea(Reg.R11, Reg.R11, Reg.RDI, 1, 0)`,
    ].join(", "),
  )
  const tpCmov4 = Array.from({ length: 8 }, () =>
    [
      `XInstr.CMov(Cond.NE, Reg.RAX, Reg.RDI)`,
      `XInstr.CMov(Cond.NE, Reg.RDX, Reg.RDI)`,
      `XInstr.CMov(Cond.NE, Reg.R10, Reg.RDI)`,
      `XInstr.CMov(Cond.NE, Reg.R11, Reg.RDI)`,
    ].join(", "),
  )
  const tpLoad4 = Array.from({ length: 8 }, () =>
    [
      `XInstr.Load(Reg.RAX, Reg.R8, 0)`,
      `XInstr.Load(Reg.RDX, Reg.R8, 8)`,
      `XInstr.Load(Reg.R10, Reg.R8, 16)`,
      `XInstr.Load(Reg.R11, Reg.R8, 24)`,
    ].join(", "),
  )
  const tpStore4 = Array.from({ length: 8 }, () =>
    [
      `XInstr.Store(Reg.R8, 0, Reg.RAX)`,
      `XInstr.Store(Reg.R8, 8, Reg.RDX)`,
      `XInstr.Store(Reg.R8, 16, Reg.R10)`,
      `XInstr.Store(Reg.R8, 24, Reg.R11)`,
    ].join(", "),
  )

  const zeroIdiom = Array.from({ length: 32 }, () => `XInstr.Xor(Reg.RAX, Reg.RAX)`)

  // Macro-fusion pair: identical 5-instruction loop body with zero loop-carried dep on R10,
  // differing ONLY in whether `Lea(R10, RDI, RSI, 1, 0)` sits before `SubImm32(RCX, 1); Jcc(NE)` (fused)
  // or between them (breaks macro-fusion while preserving flags!).
  const fusionFused = `b_fusion_fused := x86_emit([${[
    `XInstr.MovReg(Reg.RAX, Reg.RDI)`,
    `XInstr.MovReg(Reg.RDX, Reg.RSI)`,
    `XInstr.MovReg(Reg.R10, Reg.RDI)`,
    `XInstr.Add(Reg.RAX, Reg.RDI)`,
    `XInstr.Add(Reg.RDX, Reg.RDI)`,
    `XInstr.Lea(Reg.R10, Reg.RDI, Reg.RSI, 1, 0)`,
    `XInstr.SubImm32(Reg.RCX, 1)`,
    `XInstr.Jcc(Cond.NE, 3)`,
    `XInstr.Add(Reg.RAX, Reg.RDX)`,
    `XInstr.Add(Reg.RAX, Reg.R10)`,
    `XInstr.Ret`,
  ].join(", ")}])`

  const fusionBroken = `b_fusion_broken := x86_emit([${[
    `XInstr.MovReg(Reg.RAX, Reg.RDI)`,
    `XInstr.MovReg(Reg.RDX, Reg.RSI)`,
    `XInstr.MovReg(Reg.R10, Reg.RDI)`,
    `XInstr.Add(Reg.RAX, Reg.RDI)`,
    `XInstr.Add(Reg.RDX, Reg.RDI)`,
    `XInstr.SubImm32(Reg.RCX, 1)`,
    `XInstr.Lea(Reg.R10, Reg.RDI, Reg.RSI, 1, 0)`,
    `XInstr.Jcc(Cond.NE, 3)`,
    `XInstr.Add(Reg.RAX, Reg.RDX)`,
    `XInstr.Add(Reg.RAX, Reg.R10)`,
    `XInstr.Ret`,
  ].join(", ")}])`

  // Validation suite of 8 diverse hot loops with identical instruction counts (`16` body ops + `2` loop ops = 18 ops/iter)
  // so an instruction-count model ties completely, while latency, ILP, port contention, and zero-idiom separate cleanly!
  const valKernels: { name: string; body: string }[] = [
    { name: "v_zero_idiom_16", body: rep(`XInstr.Xor(Reg.RAX, Reg.RAX)`, 16) },
    {
      name: "v_par_alu_16",
      body: rep(
        `XInstr.Add(Reg.RAX, Reg.RDI), XInstr.Add(Reg.RDX, Reg.RDI), XInstr.Add(Reg.R10, Reg.RDI), XInstr.Add(Reg.R11, Reg.RDI)`,
        4,
      ),
    },
    {
      name: "v_par_load_16",
      body: rep(
        `XInstr.Load(Reg.RAX, Reg.R8, 0), XInstr.Load(Reg.RDX, Reg.R8, 8), XInstr.Load(Reg.R10, Reg.R8, 16), XInstr.Load(Reg.R11, Reg.R8, 24)`,
        4,
      ),
    },
    { name: "v_ser_alu_16", body: rep(`XInstr.Add(Reg.RAX, Reg.RDI)`, 16) },
    {
      name: "v_par_imul_16",
      body: rep(
        `XInstr.IMul(Reg.RAX, Reg.RDI), XInstr.IMul(Reg.RDX, Reg.RDI), XInstr.IMul(Reg.R10, Reg.RDI), XInstr.IMul(Reg.R11, Reg.RDI)`,
        4,
      ),
    },
    { name: "v_ser_lea_16", body: rep(`XInstr.Lea(Reg.RAX, Reg.RAX, Reg.RDI, 1, 0)`, 16) },
    {
      name: "v_mixed_imul_alu_16",
      body: rep(`XInstr.IMul(Reg.RAX, Reg.RDI), XInstr.Add(Reg.RAX, Reg.RDI)`, 8),
    },
    { name: "v_ser_imul_16", body: rep(`XInstr.IMul(Reg.RAX, Reg.RDI)`, 16) },
    { name: "v_ptr_chase_16", body: rep(`XInstr.LoadIdx(Reg.RAX, Reg.R8, Reg.RAX, 8, 0)`, 16) },
  ]

  const valDefs = valKernels.map(k => {
    const bodyExpr = `[${k.body}, XInstr.SubImm32(Reg.RCX, 1), XInstr.Jcc(Cond.NE, 0)]`
    const fullProg = [
      `XInstr.Xor(Reg.RAX, Reg.RAX)`,
      `XInstr.MovReg(Reg.RDX, Reg.RSI)`,
      `XInstr.MovReg(Reg.R10, Reg.RDI)`,
      `XInstr.MovReg(Reg.R11, Reg.RSI)`,
      k.body,
      `XInstr.SubImm32(Reg.RCX, 1)`,
      `XInstr.Jcc(Cond.NE, 4)`,
      `XInstr.Add(Reg.RAX, Reg.RDX)`,
      `XInstr.Ret`,
    ].join(", ")
    return [
      `body_${k.name} := ${bodyExpr}`,
      `b_${k.name} := x86_emit([${fullProg}])`,
    ].join("\n")
  })

  return [
    `open use raw "${join(ROOT, "lib/prelude.disp")}"`,
    `open use raw "${join(ROOT, "lib/list.disp")}"`,
    `open use raw "${join(ROOT, "lib/wasm/u64.disp")}"`,
    `open use raw "${join(ROOT, "lib/x86/isa.disp")}"`,
    `open use raw "${join(ROOT, "lib/x86/emit.disp")}"`,
    wrapLoop("lat_alu", latAlu),
    wrapLoop("lat_imul", latImul),
    wrapLoop("lat_shift", latShift),
    wrapLoop("lat_lea", latLea),
    wrapLoop("lat_cmov", latCmov),
    wrapLoop("lat_load", latLoad, 5, true),
    wrapLoop("lat_push_pop", latPushPop),
    wrapLoop("tp_alu", tpAlu6),
    wrapLoop("tp_imul", tpImul4),
    wrapLoop("tp_shift", tpShift4),
    wrapLoop("tp_lea", tpLea4),
    wrapLoop("tp_cmov", tpCmov4),
    wrapLoop("tp_load", tpLoad4),
    wrapLoop("tp_store", tpStore4),
    wrapLoop("zero_idiom", zeroIdiom),
    fusionFused,
    fusionBroken,
    ...valDefs,
  ].join("\n")
}

const VAL_KERNEL_NAMES = [
  "v_zero_idiom_16",
  "v_par_alu_16",
  "v_par_load_16",
  "v_ser_alu_16",
  "v_par_imul_16",
  "v_ser_lea_16",
  "v_mixed_imul_alu_16",
  "v_ser_imul_16",
  "v_ptr_chase_16",
] as const

/// Run automated microbenchmark calibration on the host x86-64 CPU, fit `X86CpuModel`,
/// validate Kendall-tau correlation via `lib/x86/sim.disp` vs hardware cycles, and optionally store.
export function calibrateHostCpu(session: WasmEvalSession, opts: CalibrateOpts = {}): CalibrationReport {
  if (!session.x86Supported?.()) {
    throw new Error("calibrateHostCpu: native x86-64 execution is not supported on this host")
  }
  const cpu = session.x86CpuInfo!()
  const loopIters = opts.loopIters ?? 160
  const benchOpts: X86BenchOpts = {
    warmup: opts.warmup ?? 16,
    samples: opts.samples ?? 15,
    innerReps: 1,
    alignOffsets: opts.alignOffsets ?? [0, 16],
    ...(opts.sandboxTimeoutMs ? { sandboxTimeoutMs: opts.sandboxTimeoutMs } : {}),
  }

  // 1. Emit all calibration + validation kernels using pure Disp `lib/x86/emit.disp`.
  const probeSrc = buildProbeProgramSource()
  const items = parseProgram(probeSrc, join(ROOT, "test", "_x86_calibrate_probes.disp"), {
    session: session as never,
  }) as unknown as Array<{ kind: string; name: string; tree: number }>
  const defs = new Map<string, number>()
  for (const it of items) {
    if (it.kind === "Def") defs.set(it.name, it.tree)
  }

  const measureRawTicksPerOp = (name: string, opsPerIter: number, iters = loopIters, mem: bigint[] = [0n, 0n, 0n, 0n]): number => {
    const h = defs.get(`b_${name}`)
    if (h === undefined) throw new Error(`calibrateHostCpu: missing emitted probe b_${name}`)
    const bytes = session.x86DecodeDispBytes!(h)
    // Args: rdi=1, rsi=2, rdx=3, rcx=iters
    const r = session.x86BenchCycles!(bytes, [1n, 2n, 3n, BigInt(iters)], mem, benchOpts)
    return r.netCycles / (iters * opsPerIter)
  }

  // On `rdtscp`, invariant TSC ticks run at nominal base frequency rather than boosted core clock,
  // scaling all raw tick measurements by `TSC_freq / Core_freq`. A serial `add rax, rax` chain
  // (`lat_alu`) is strictly 1.0 core cycle/op on every x86-64 CPU, so normalizing by `1 / rawLatAlu`
  // converts invariant TSC ticks into true core cycles (while `rdpru-aperf` already counts core cycles).
  const rawLatAlu = measureRawTicksPerOp("lat_alu", 32)
  const tscToCoreScale =
    cpu.counterKind === "rdpru-aperf" || rawLatAlu <= 0
      ? 1.0
      : Math.max(0.5, Math.min(3.5, 1.0 / rawLatAlu))

  const measureCyclesPerOp = (name: string, opsPerIter: number, iters = loopIters, mem: bigint[] = [0n, 0n, 0n, 0n]): number =>
    measureRawTicksPerOp(name, opsPerIter, iters, mem) * tscToCoreScale

  // 2. Measure latencies & reciprocal throughputs on host silicon (in core cycles).
  const rawProbes: Record<string, number> = {
    lat_alu: rawLatAlu * tscToCoreScale,
    lat_imul: measureCyclesPerOp("lat_imul", 32),
    lat_shift: measureCyclesPerOp("lat_shift", 32),
    lat_lea: measureCyclesPerOp("lat_lea", 32),
    lat_cmov: measureCyclesPerOp("lat_cmov", 32),
    lat_load: measureCyclesPerOp("lat_load", 32),
    lat_push_pop: measureCyclesPerOp("lat_push_pop", 32),
    tp_alu: measureCyclesPerOp("tp_alu", 36),
    tp_imul: measureCyclesPerOp("tp_imul", 32),
    tp_shift: measureCyclesPerOp("tp_shift", 32),
    tp_lea: measureCyclesPerOp("tp_lea", 32),
    tp_cmov: measureCyclesPerOp("tp_cmov", 32),
    tp_load: measureCyclesPerOp("tp_load", 32),
    tp_store: measureCyclesPerOp("tp_store", 32),
    zero_idiom: measureCyclesPerOp("zero_idiom", 32),
    fusion_fused: measureCyclesPerOp("fusion_fused", 1, loopIters * 4),
    fusion_broken: measureCyclesPerOp("fusion_broken", 1, loopIters * 4),
  }

  // 3. Fit microarchitectural parameters cleanly from hardware measurements.
  const clampLat = (v: number, lo: number, hi: number) => Math.max(lo, Math.min(hi, Math.round(v)))
  const portsFromTp = (tp: number, maxPorts: number) =>
    Math.max(1, Math.min(maxPorts, Math.round(1 / Math.max(0.15, tp))))

  const aluPorts = portsFromTp(rawProbes.tp_alu!, 4)
  const imulPorts = portsFromTp(rawProbes.tp_imul!, 2)
  const shiftPorts = portsFromTp(rawProbes.tp_shift!, 4)
  const leaPorts = portsFromTp(rawProbes.tp_lea!, 4)
  const cmovPorts = portsFromTp(rawProbes.tp_cmov!, 4)
  const loadPorts = portsFromTp(rawProbes.tp_load!, 2)
  const storePorts = portsFromTp(rawProbes.tp_store!, 2)

  const zeroIdiom = rawProbes.zero_idiom! < rawProbes.lat_alu! * 0.65
  // Macro-fusion: fused loop uses fewer cycles/iter than broken-fusion loop (or <= 1.15 cyc/iter for 5 ops)
  const macroFusion = rawProbes.fusion_fused! < rawProbes.fusion_broken! * 0.96 || rawProbes.fusion_fused! <= 1.25
  const issueWidth = Math.max(4, Math.min(6, Math.round(1 / Math.max(0.16, rawProbes.tp_alu!)) + (zeroIdiom ? 2 : 0)))
  const retireWidth = Math.max(issueWidth, zeroIdiom ? Math.min(8, Math.round(1 / Math.max(0.125, rawProbes.zero_idiom!))) : issueWidth)
  const robSize = cpu.vendor === "AuthenticAMD" && cpu.family >= 25 ? 256 : 192

  const classes: Record<string, CpuClassCost> = {
    alu: {
      lat: clampLat(rawProbes.lat_alu!, 1, 2),
      uops: 1,
      portMask: aluPortMaskFromCount(aluPorts),
      measuredLatCycles: rawProbes.lat_alu!,
      measuredTputCycles: rawProbes.tp_alu!,
    },
    imul: {
      lat: clampLat(rawProbes.lat_imul!, 2, 6),
      uops: 1,
      portMask: aluPortMaskFromCount(imulPorts, true),
      measuredLatCycles: rawProbes.lat_imul!,
      measuredTputCycles: rawProbes.tp_imul!,
    },
    shift: {
      lat: clampLat(rawProbes.lat_shift!, 1, 2),
      uops: 1,
      portMask: aluPortMaskFromCount(shiftPorts),
      measuredLatCycles: rawProbes.lat_shift!,
      measuredTputCycles: rawProbes.tp_shift!,
    },
    lea: {
      lat: clampLat(rawProbes.lat_lea!, 1, 3),
      uops: 1,
      portMask: aluPortMaskFromCount(leaPorts),
      measuredLatCycles: rawProbes.lat_lea!,
      measuredTputCycles: rawProbes.tp_lea!,
    },
    cmov: {
      lat: clampLat(rawProbes.lat_cmov!, 1, 3),
      uops: 1,
      portMask: aluPortMaskFromCount(cmovPorts),
      measuredLatCycles: rawProbes.lat_cmov!,
      measuredTputCycles: rawProbes.tp_cmov!,
    },
    load: {
      lat: clampLat(rawProbes.lat_load!, 3, 6),
      uops: 1,
      portMask: loadPorts >= 2 ? 48 : 16, // AGU0|AGU1 or AGU0
      measuredLatCycles: rawProbes.lat_load!,
      measuredTputCycles: rawProbes.tp_load!,
    },
    store: {
      lat: 1,
      uops: 1,
      portMask: storePorts >= 2 ? 80 : 64,
      measuredTputCycles: rawProbes.tp_store!,
    },
    branch: {
      lat: 1,
      uops: 1,
      portMask: 9, // ALU0 | ALU3
    },
    push_pop: {
      lat: clampLat(rawProbes.lat_push_pop! * 2, 1, 4),
      uops: 2,
      portMask: 112, // AGU0|AGU1|Store
      measuredLatCycles: rawProbes.lat_push_pop!,
    },
  }

  const dispModelExpr = buildDispCpuModelExpr({
    issueWidth,
    retireWidth,
    robSize,
    macroFusion,
    zeroIdiom,
    classes,
  })

  // 4. Evaluate `lib/x86/sim.disp` (calibrated) and `lib/x86/cost.disp` (weak v0) on the 8 validation kernels!
  const simEvalSrc = [
    probeSrc,
    `open use raw "${join(ROOT, "lib/x86/cost.disp")}"`,
    `open use raw "${join(ROOT, "lib/x86/sim.disp")}"`,
    `cal_model := ${dispModelExpr}`,
    ...VAL_KERNEL_NAMES.map(k => `sim_${k} := x86_sim_loop_x4(cal_model, body_${k}, 4)`),
    ...VAL_KERNEL_NAMES.map(k => `v0_${k} := x86_block_cost_x4(X86CostTable.default_v0, body_${k}).fst`),
  ].join("\n")

  const simItems = parseProgram(simEvalSrc, join(ROOT, "test", "_x86_calibrate_validate.disp"), {
    session: session as never,
  }) as unknown as Array<{ kind: string; name: string; tree: number }>
  const simDefs = new Map<string, number>()
  for (const it of simItems) {
    if (it.kind === "Def") simDefs.set(it.name, it.tree)
  }

  const kernels: ValidationKernelResult[] = []
  for (const name of VAL_KERNEL_NAMES) {
    const measuredCyclesPerIter = measureCyclesPerOp(name, 1, loopIters)
    const simCyclesPerIter = decodeNatHandle(session, simDefs.get(`sim_${name}`)!) / 4
    const v0StaticCyclesPerIter = decodeNatHandle(session, simDefs.get(`v0_${name}`)!) / 4
    kernels.push({
      name,
      measuredCyclesPerIter,
      simCyclesPerIter,
      v0StaticCyclesPerIter,
      instrCount: 18,
    })
  }

  const measuredVec = kernels.map(k => k.measuredCyclesPerIter)
  const simVec = kernels.map(k => k.simCyclesPerIter)
  const v0Vec = kernels.map(k => k.v0StaticCyclesPerIter)
  const countVec = kernels.map(k => k.instrCount)

  const kendallTau = kendallTauB(simVec, measuredVec)
  const v0KendallTau = kendallTauB(v0Vec, measuredVec)
  const instrCountKendallTau = kendallTauB(countVec, measuredVec)
  const mape = (preds: number[], meas: number[]) =>
    preds.reduce((acc, p, i) => acc + Math.abs(p - meas[i]!) / Math.max(0.1, meas[i]!), 0) / preds.length
  const simMape = mape(simVec, measuredVec)
  const v0Mape = mape(v0Vec, measuredVec)

  // 5. Persist empirical model into `RefinementStore` if provided.
  let storedNode: CpuCostModelNode | undefined
  if (opts.store) {
    storedNode = opts.store.putCpuCostModel({
      cpuId: cpu.cpuId,
      vendor: cpu.vendor,
      brand: cpu.brand,
      counterKind: cpu.counterKind,
      modelVersion: 1,
      issueWidth,
      retireWidth,
      robSize,
      zeroIdiom,
      macroFusion,
      classes,
      validation: {
        kendallTau,
        baselineKendallTau: v0KendallTau,
        kernelCount: kernels.length,
      },
    })
  }

  return {
    cpu,
    issueWidth,
    retireWidth,
    robSize,
    zeroIdiom,
    macroFusion,
    classes,
    rawProbes,
    dispModelExpr,
    validation: {
      kendallTau,
      v0KendallTau,
      instrCountKendallTau,
      simMape,
      v0Mape,
      kernels,
    },
    ...(storedNode ? { storedNode } : {}),
  }
}
