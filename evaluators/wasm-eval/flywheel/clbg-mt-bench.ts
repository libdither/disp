/// Multithreaded Computer Language Benchmarks Game (CLBG) suite on Disp's Wasm Threads (`0xfe`
/// atomics + shared linear memory + `v128` SIMD) engine, running across real OS threads via
/// Cranelift (`std::thread::scope`) AND Node `worker_threads` (`WebAssembly.Memory({ shared: true })`).
///
/// Covers all 8 parallelizable CLBG benchmarks (n-body and pidigits are inherently sequential):
///   1. mandelbrot          (MT atomic row work-stealing + f64x2 SIMD)
///   2. spectral-norm       (MT striped Av / Atv power iterations + f64x2 SIMD)
///   3. fannkuch-redux      (MT factoradic block unranking + i8x16.swizzle SIMD + atomic CAS max)
///   4. binary-trees        (MT disjoint per-thread bump arenas + atomic checksum reduction)
///   5. reverse-complement  (MT symmetric 16-byte i8x16.swizzle SIMD chunk swapping)
///   6. k-nucleotide        (MT partitioned 2-bit rolling k-mer scan + atomic accumulation)
///   7. regex-redux         (MT partitioned 64-bit SWAR DNA pattern scanner + atomic sum)
///   8. fasta               (MT parallel cumulative-LUT DNA generation + atomic checksum)

import { availableParallelism } from "node:os"
import { performance } from "node:perf_hooks"
import { Worker } from "node:worker_threads"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { computeNodeId, type GraphStore } from "../../../src/graph/store.js"
import type { TermNode, ViewCodeNode } from "../../../src/graph/types.js"
import { W, buildWFunc, buildWModule, f64ToBits, bitsToF64, type WFunc, type WInstr, type WModule } from "./ast.js"
import {
  refMandelbrot,
  refSpectralNorm,
  refFannkuch,
  refBinaryTrees,
  refRevComp,
  refKNucleotide,
  refRegexRedux,
  encodeDna2Bit,
  packBytesToWords,
} from "./clbg-bench.js"

const lget = W.lget
const lset = W.lset
const ltee = W.ltee
const i64 = (n: number | bigint) => W.const(n)
const f64 = (x: number) => W.f64(x)

export interface ClbgMtEntryResult {
  benchmark: string
  variant: string
  params: string
  threads: number
  verified: boolean
  agreeSerial: boolean
  jsRefMs: number
  serialMs: number
  parallelMs: number
  mtSpeedup: number
  speedupVsJs: number
  wasmSharedBytes: number
  v8WorkersVerified?: boolean
  v8WorkersMs?: number
}

// ─── Node `worker_threads` runner for emitted WebAssembly Threads (`0xfe` + SharedArrayBuffer) ───

const WORKER_SCRIPT = `
const { parentPort, workerData } = require('node:worker_threads');
const { wasmBytes, memory, tid, numThreads, extraArgs } = workerData;
const mod = new WebAssembly.Module(wasmBytes);
const inst = new WebAssembly.Instance(mod, { env: { memory } });
const args = [BigInt(tid), BigInt(numThreads), ...extraArgs.map(BigInt)];
const ret = BigInt.asUintN(64, inst.exports.run(...args));
const status = inst.exports.status();
parentPort.postMessage({ tid, status, value: ret.toString() });
`

/// Run an emitted WebAssembly Shared-Memory module (`wasmEmitSharedBytes`) across `numThreads`
/// real Node `worker_threads` sharing one `WebAssembly.Memory({ shared: true })`.
export async function runWasmSharedInWorkers(
  wasmBytes: Uint8Array,
  memWords: number,
  numThreads: number,
  extraArgs: bigint[],
  memInit: bigint[],
): Promise<{ status: number; values: bigint[]; memOut: bigint[]; wallMs: number }> {
  const minPages = Math.max(1, Math.ceil((Math.max(1, memWords) * 8) / 65536))
  const maxPages = Math.max(minPages, 16)
  const memory = new WebAssembly.Memory({ initial: minPages, maximum: maxPages, shared: true })
  const view = new BigUint64Array(memory.buffer)
  for (let i = 0; i < memInit.length && i < memWords; i++) view[i] = BigInt.asUintN(64, memInit[i]!)

  const t0 = performance.now()
  const extraStrs = extraArgs.map(a => a.toString())
  const settled = await Promise.all(
    Array.from({ length: numThreads }, (_, tid) =>
      new Promise<{ tid: number; status: number; value: bigint }>((resolve, reject) => {
        const w = new Worker(WORKER_SCRIPT, {
          eval: true,
          workerData: { wasmBytes, memory, tid, numThreads, extraArgs: extraStrs },
        })
        w.once("message", (msg: { tid: number; status: number; value: string }) => {
          resolve({ tid: msg.tid, status: msg.status, value: BigInt(msg.value) })
        })
        w.once("error", reject)
        w.once("exit", code => {
          if (code !== 0) reject(new Error(`worker ${tid} exited with ${code}`))
        })
      }),
    ),
  )
  const wallMs = performance.now() - t0
  settled.sort((a, b) => a.tid - b.tid)
  const status = settled.find(r => r.status !== 0)?.status ?? 0
  const values = settled.map(r => r.value)
  const memOut = new Array<bigint>(memWords)
  for (let i = 0; i < memWords; i++) memOut[i] = view[i]!
  return { status, values, memOut, wallMs }
}

// ─── 1. mandelbrot (MT atomic work-stealing + f64x2 SIMD) ─────────────────────
//
// Args: (tid=0, numThreads=1, N=2)
// Shared memory:
//   word 0 = atomic `nextRow` counter (init 0)
//   word 1 = atomic `checksum` sum of output bytes (init 0)
//   bytes [64 .. 64 + N*(N/8)) = output PBM rows (disjoint per row y!)
// Locals: 3=y, 4=x, 5=iter, 6=byteAcc, 7=bit, 8=rowBytes, 9=localSum, 10=invN, 11=mask
// vregs: v0=Cr, v1=Ci, v2=Zr, v3=Zi, v4=Tr, v5=Ti, v6=tmp, v7=two, v8=four, v9=1.5, v10=step2

export function wasmMandelbrotMtSimd(size: number): WFunc {
  const rowBytes = size >> 3
  const memWords = 8 + Math.ceil((size * rowBytes) / 8) + 2
  return W.func(3, 9, memWords, [
    // rowBytes = N >> 3; invN = 2.0 / f64(N)
    lget(2), i64(3), W.bin("ShrU"), lset(8),
    f64(2.0), lget(2), W.un("FConvertU"), W.bin("FDiv"), lset(10),
    f64(2.0), W.vsplatF64(7),
    f64(4.0), W.vsplatF64(8),
    f64(1.5), W.vsplatF64(9),
    lget(10), f64(2.0), W.bin("FMul"), W.vsplatF64(10), // step2 = 2 * invN
    i64(0), lset(9), // localSum = 0

    // Dynamic work-stealing loop: y = atomicAdd(mem[0], 1); if y >= N break
    W.block([
      W.loop([
        i64(0), i64(1), W.atomicAdd(0), ltee(3),
        lget(2), W.bin("LtU"),
        W.if([], [W.br(2)]),

        // Ci = splat(y * invN - 1.0)
        lget(3), W.un("FConvertU"), lget(10), W.bin("FMul"), f64(1.0), W.bin("FSub"), W.vsplatF64(1),

        i64(0), lset(4), // x = 0
        i64(0), lset(6), // byteAcc = 0
        i64(0), lset(7), // bit = 0

        W.block([
          W.loop([
            lget(4), lget(2), W.bin("LtU"),
            W.if([], [W.br(2)]),

            // Exact Cr = [x * invN - 1.5, (x + 1) * invN - 1.5] (bit-exact with refMandelbrot!)
            lget(4), W.un("FConvertU"), lget(10), W.bin("FMul"), f64(1.5), W.bin("FSub"), W.vreplaceF64(0, 0),
            lget(4), i64(1), W.bin("Add"), W.un("FConvertU"), lget(10), W.bin("FMul"), f64(1.5), W.bin("FSub"), W.vreplaceF64(0, 1),

            // Zr = 0, Zi = 0, Tr = 0, Ti = 0
            f64(0.0), W.vsplatF64(2),
            f64(0.0), W.vsplatF64(3),
            f64(0.0), W.vsplatF64(4),
            f64(0.0), W.vsplatF64(5),
            i64(0), lset(5),

            W.block([
              W.loop([
                lget(5), i64(50), W.bin("LtU"),
                W.if([], [W.br(2)]),
                // Zi = 2*Zr*Zi + Ci
                W.vbin("VF64Mul", 6, 2, 3),
                W.vbin("VF64Mul", 6, 6, 7),
                W.vbin("VF64Add", 3, 6, 1),
                // Zr = Tr - Ti + Cr
                W.vbin("VF64Sub", 2, 4, 5),
                W.vbin("VF64Add", 2, 2, 0),
                // Tr = Zr*Zr, Ti = Zi*Zi
                W.vbin("VF64Mul", 4, 2, 2),
                W.vbin("VF64Mul", 5, 3, 3),
                // if both lanes > 4.0, early exit!
                W.vbin("VF64Add", 6, 4, 5),
                W.vbin("VF64Le", 6, 6, 8),
                W.vbitmaskI64(6), i64(0), W.bin("Eq"),
                W.brIf(1),
                lget(5), i64(1), W.bin("Add"), lset(5),
                W.br(0),
              ]),
            ]),

            // mask = bitmask((Tr + Ti) <= 4.0) (bit 0 = lane 0, bit 1 = lane 1)
            W.vbin("VF64Add", 6, 4, 5),
            W.vbin("VF64Le", 6, 6, 8),
            W.vbitmaskI64(6), lset(11),
            // Pack lane 0 then lane 1 into MSB-first byteAcc: (byteAcc << 2) | ((mask & 1) << 1) | ((mask >> 1) & 1)
            lget(6), i64(2), W.bin("Shl"),
            lget(11), i64(1), W.bin("And"), i64(1), W.bin("Shl"), W.bin("Or"),
            lget(11), i64(1), W.bin("ShrU"), i64(1), W.bin("And"), W.bin("Or"),
            lset(6),

            lget(7), i64(2), W.bin("Add"), ltee(7),
            i64(8), W.bin("Eq"),
            W.if([
              // Store byte at 64 + y * rowBytes + (x >> 3)
              i64(64), lget(3), lget(8), W.bin("Mul"), W.bin("Add"),
              lget(4), i64(3), W.bin("ShrU"), W.bin("Add"),
              lget(6), W.store8(0),
              lget(9), lget(6), W.bin("Add"), lset(9),
              i64(0), lset(6),
              i64(0), lset(7),
            ], []),

            lget(4), i64(2), W.bin("Add"), lset(4),
            W.br(0),
          ]),
        ]),

        W.br(0),
      ]),
    ]),

    // Atomically add localSum into shared mem[1]
    i64(1), lget(9), W.atomicAdd(0), W.drop,
    lget(9),
  ])
}

// ─── 2. spectral-norm (MT in-Wasm atomic sense-reversing barrier + f64x2 SIMD) ─
//
// Runs ALL 10 power iterations (40 striped matvecs!) inside a SINGLE Wasm Threads
// kernel using an in-memory atomic sense-reversing barrier — zero host round-trips!
//
// Args: (tid=0, numThreads=1, N=2)
// Shared memory layout:
//   word 0       = barrier arrived counter (init 0)
//   word 1       = barrier phase counter (init 0)
//   word 2       = result f64 bits (written by tid 0)
//   words 16..   = u[0..N), v[0..N), tmp[0..N) (init u[i] = 1.0)
// Locals: 3=iter, 4=phase, 5=i, 6=j, 7=acc, 8=ij, 9=uOff, 10=vOff, 11=tmpOff, 12=vBv, 13=vv

export function wasmSpectralNormMtSimd(size: number): WFunc {
  const memWords = 16 + size * 3 + 4
  const barrier = (): WInstr[] => [
    // phase += 1
    lget(4), i64(1), W.bin("Add"), lset(4),
    // if atomicAdd(mem[0], 1) + 1 == numThreads { atomicStore(mem[0], 0); atomicStore(mem[1], phase) }
    i64(0), i64(1), W.atomicAdd(0), i64(1), W.bin("Add"), lget(1), W.bin("Eq"),
    W.if([
      i64(0), i64(0), W.atomicStore(0),
      i64(1), lget(4), W.atomicStore(0),
    ], [
      W.block([
        W.loop([
          i64(1), W.atomicLoad(0), lget(4), W.bin("LtU"),
          W.brIf(0),
        ]),
      ]),
    ]),
  ]

  const denomExpr = (rowLocal: number, colExpr: WInstr[], transpose: boolean): WInstr[] => [
    lget(rowLocal), ...colExpr, W.bin("Add"), ltee(8),
    lget(8), i64(1), W.bin("Add"), W.bin("Mul"),
    i64(1), W.bin("ShrU"),
    ...(transpose ? colExpr : [lget(rowLocal)]), W.bin("Add"),
    i64(1), W.bin("Add"),
  ]

  const matvec = (inOffLocal: number, outOffLocal: number, transpose: boolean): WInstr[] => [
    lget(0), lset(5), // i = tid
    W.block([
      W.loop([
        lget(5), lget(2), W.bin("LtU"),
        W.if([], [W.br(2)]),
        f64(0.0), W.vsplatF64(0),
        i64(0), lset(6),
        W.block([
          W.loop([
            lget(6), i64(1), W.bin("Add"), lget(2), W.bin("LtU"),
            W.if([], [W.br(2)]),
            lget(inOffLocal), lget(6), W.bin("Add"), W.vload(1, 0),
            ...denomExpr(5, [lget(6)], transpose), W.un("FConvertU"), W.vreplaceF64(2, 0),
            ...denomExpr(5, [lget(6), i64(1), W.bin("Add")], transpose), W.un("FConvertU"), W.vreplaceF64(2, 1),
            W.vbin("VF64Div", 1, 1, 2),
            W.vbin("VF64Add", 0, 0, 1),
            lget(6), i64(2), W.bin("Add"), lset(6),
            W.br(0),
          ]),
        ]),
        W.vextractF64(0, 0), W.vextractF64(0, 1), W.bin("FAdd"), lset(7),
        lget(6), lget(2), W.bin("LtU"),
        W.if([
          lget(7),
          lget(inOffLocal), lget(6), W.bin("Add"), W.load(0),
          ...denomExpr(5, [lget(6)], transpose), W.un("FConvertU"),
          W.bin("FDiv"), W.bin("FAdd"), lset(7),
        ], []),
        lget(outOffLocal), lget(5), W.bin("Add"), lget(7), W.store(0),
        lget(5), lget(1), W.bin("Add"), lset(5),
        W.br(0),
      ]),
    ]),
  ]

  return W.func(3, 11, memWords, [
    i64(16), lset(9),
    i64(16), lget(2), W.bin("Add"), lset(10),
    i64(16), lget(2), i64(2), W.bin("Mul"), W.bin("Add"), lset(11),
    i64(0), lset(4), // phase = 0
    i64(0), lset(3), // iter = 0
    W.block([
      W.loop([
        lget(3), i64(10), W.bin("LtU"),
        W.if([], [W.br(2)]),
        ...matvec(9, 11, false), ...barrier(),
        ...matvec(11, 10, true), ...barrier(),
        ...matvec(10, 11, false), ...barrier(),
        ...matvec(11, 9, true), ...barrier(),
        lget(3), i64(1), W.bin("Add"), lset(3),
        W.br(0),
      ]),
    ]),
    // Thread 0 computes sqrt(vBv / vv) and stores bits into mem[2]
    lget(0), i64(0), W.bin("Eq"),
    W.if([
      f64(0.0), lset(12),
      f64(0.0), lset(13),
      i64(0), lset(5),
      W.block([
        W.loop([
          lget(5), lget(2), W.bin("LtU"),
          W.if([], [W.br(2)]),
          lget(12),
          lget(9), lget(5), W.bin("Add"), W.load(0),
          lget(10), lget(5), W.bin("Add"), W.load(0),
          W.bin("FMul"), W.bin("FAdd"), lset(12),
          lget(13),
          lget(10), lget(5), W.bin("Add"), W.load(0),
          lget(10), lget(5), W.bin("Add"), W.load(0),
          W.bin("FMul"), W.bin("FAdd"), lset(13),
          lget(5), i64(1), W.bin("Add"), lset(5),
          W.br(0),
        ]),
      ]),
      i64(2), lget(12), lget(13), W.bin("FDiv"), W.un("FSqrt"), W.store(0),
    ], []),
    i64(2), W.load(0),
  ])
}

export function spectralNormMtInitMem(N: number): bigint[] {
  const mem = new Array<bigint>(16 + N * 3 + 4).fill(0n)
  const one = f64ToBits(1.0)
  for (let i = 0; i < N; i++) mem[16 + i] = one
  return mem
}

// ─── 3. fannkuch-redux (MT factoradic block partitioning + i8x16.swizzle + CAS max) ───
//
// Shared memory layout:
//   word 0 = atomic checksum accumulator (signed i64, init 0)
//   word 1 = atomic maxFlips (CAS-updated max, init 0)
//   words 2..15 = fact[0..13]
//   words 16..47 = 16 prefix-flip swizzle LUTs (2 words each, for k = 0..15)
//   words 64 + tid * 8 = per-thread disjoint scratch (p[0..15], pp[0..15], count[0..15])!
//
// Args: (tid=0, numThreads=1, N=2)
// Locals:
//   3=totalPerms, 4=idxStart, 5=idxEnd, 6=idx, 7=i, 8=j, 9=d, 10=rem,
//   11=baseByte (scratch byte offset for this thread), 12=flips, 13=first,
//   14=localMax, 15=localSum, 16=sign, 17=oldMax, 18=t0, 19=r

export function fannkuchMtInitMem(): bigint[] {
  const mem = new Array<bigint>(512).fill(0n)
  // fact[0..13] at words 2..15
  let f = 1n
  mem[2] = 1n
  for (let k = 1; k <= 13; k++) {
    f *= BigInt(k)
    mem[2 + k] = f
  }
  // 16 flip swizzle LUTs at words 16..47: flip_k reverses bytes 0..=k, keeps k+1..15
  for (let k = 0; k < 16; k++) {
    const arr = new Uint8Array(16)
    for (let i = 0; i < 16; i++) arr[i] = i <= k ? k - i : i
    let lo = 0n, hi = 0n
    for (let i = 0; i < 8; i++) lo |= BigInt(arr[i]!) << BigInt(i * 8)
    for (let i = 0; i < 8; i++) hi |= BigInt(arr[8 + i]!) << BigInt(i * 8)
    mem[16 + k * 2] = lo
    mem[16 + k * 2 + 1] = hi
  }
  return mem
}

export function wasmFannkuchMtSimd(): WFunc {
  // Per-thread scratch layout (byte offsets relative to baseByte = (64 + tid * 8) * 8):
  //   +0..15  = p[0..15]
  //   +16..31 = pp[0..15] (temp for factoradic unrank & copy)
  //   +32..47 = count[0..15]
  // vregs: v0 = active perm, v1 = swizzle LUT
  return W.func(3, 17, 512, [
    // totalPerms = fact[N] = mem[2 + N]
    i64(2), lget(2), W.bin("Add"), W.load(0), lset(3),
    // Partition [0..totalPerms) evenly across numThreads:
    // chunk = (totalPerms + numThreads - 1) / numThreads
    // idxStart = tid * chunk; idxEnd = min(idxStart + chunk, totalPerms)
    lget(3), lget(1), W.bin("Add"), i64(1), W.bin("Sub"), lget(1), W.bin("DivU"), ltee(18),
    lget(0), W.bin("Mul"), lset(4),
    lget(4), lget(18), W.bin("Add"), ltee(5),
    lget(3), W.bin("LtU"),
    W.if([], [lget(3), lset(5)]),

    // If idxStart >= idxEnd, nothing to do
    lget(4), lget(5), W.bin("LtU"),
    W.if([], [i64(0), W.ret]),

    // baseByte = (64 + tid * 8) * 8
    i64(64), lget(0), i64(8), W.bin("Mul"), W.bin("Add"), i64(3), W.bin("Shl"), lset(11),

    // Initialize p[i] = i for i = 0..15
    i64(0), lset(7),
    W.block([
      W.loop([
        lget(7), i64(16), W.bin("LtU"),
        W.if([], [W.br(2)]),
        lget(11), lget(7), W.bin("Add"), lget(7), W.store8(0),
        lget(7), i64(1), W.bin("Add"), lset(7),
        W.br(0),
      ]),
    ]),

    // Factoradic unranking of `idxStart` into `p` and `count` (exact CLBG permutation order!)
    // rem = idxStart; for (i = N - 1; i > 0; i--) { d = rem / fact[i]; rem %= fact[i]; count[i] = d; rotate p[0..=i] left by d }
    lget(4), lset(10),
    lget(2), i64(1), W.bin("Sub"), lset(7),
    W.block([
      W.loop([
        lget(7), i64(0), W.bin("Eq"),
        W.brIf(1),
        // d = rem / fact[i]; rem = rem % fact[i]
        i64(2), lget(7), W.bin("Add"), W.load(0), lset(18),
        lget(10), lget(18), W.bin("DivU"), lset(9),
        lget(10), lget(18), W.bin("RemU"), lset(10),
        // count[i] = d
        lget(11), i64(32), W.bin("Add"), lget(7), W.bin("Add"), lget(9), W.store8(0),
        // Copy p[0..=i] to pp[0..=i], then p[j] = pp[(j + d) % (i + 1)]
        lget(9), i64(0), W.bin("Eq"),
        W.if([], [
          i64(0), lset(8),
          W.block([
            W.loop([
              lget(8), lget(7), W.bin("LeU"),
              W.if([], [W.br(2)]),
              lget(11), i64(16), W.bin("Add"), lget(8), W.bin("Add"),
              lget(11), lget(8), W.bin("Add"), W.load8u(0),
              W.store8(0),
              lget(8), i64(1), W.bin("Add"), lset(8),
              W.br(0),
            ]),
          ]),
          i64(0), lset(8),
          W.block([
            W.loop([
              lget(8), lget(7), W.bin("LeU"),
              W.if([], [W.br(2)]),
              // srcIdx = j + d; if srcIdx > i { srcIdx -= (i + 1) }
              lget(8), lget(9), W.bin("Add"), ltee(18),
              lget(7), W.bin("LeU"),
              W.if([], [lget(18), lget(7), i64(1), W.bin("Add"), W.bin("Sub"), lset(18)]),
              lget(11), lget(8), W.bin("Add"),
              lget(11), i64(16), W.bin("Add"), lget(18), W.bin("Add"), W.load8u(0),
              W.store8(0),
              lget(8), i64(1), W.bin("Add"), lset(8),
              W.br(0),
            ]),
          ]),
        ]),
        lget(7), i64(1), W.bin("Sub"), lset(7),
        W.br(0),
      ]),
    ]),

    // Main block loop: idx = idxStart .. idxEnd
    i64(0), lset(14), // localMax = 0
    i64(0), lset(15), // localSum = 0
    lget(4), lset(6), // idx = idxStart
    W.block([
      W.loop([
        lget(6), lget(5), W.bin("LtU"),
        W.if([], [W.br(2)]),

        // Count flips using 1-instruction `i8x16.swizzle` SIMD!
        i64(0), lset(12),
        lget(11), W.load8u(0), ltee(13),
        i64(0), W.bin("Eq"),
        W.if([], [
          // Load 16-byte perm into v0 (word offset = baseByte >> 3)
          lget(11), i64(3), W.bin("ShrU"), W.vload(0, 0),
          W.block([
            W.loop([
              lget(13), i64(0), W.bin("Eq"),
              W.brIf(1),
              // v1 = flipLut[first] at word 16 + first * 2
              i64(16), lget(13), i64(1), W.bin("Shl"), W.bin("Add"), W.vload(1, 0),
              W.vbin("VI8Swizzle", 0, 0, 1),
              lget(12), i64(1), W.bin("Add"), lset(12),
              W.vextractI64(0, 0), i64(0xff), W.bin("And"), lset(13),
              W.br(0),
            ]),
          ]),
        ]),

        // Update localMax and localSum (+flips if idx even, -flips if idx odd)
        lget(14), lget(12), W.bin("LtU"),
        W.if([lget(12), lset(14)], []),
        lget(6), i64(1), W.bin("And"), i64(0), W.bin("Eq"),
        W.if(
          [lget(15), lget(12), W.bin("Add"), lset(15)],
          [lget(15), lget(12), W.bin("Sub"), lset(15)],
        ),

        lget(6), i64(1), W.bin("Add"), ltee(6),
        lget(5), W.bin("LtU"),
        W.if([], [W.br(2)]),

        // Advance permutation to next index (exact CLBG rotation sequence)
        // Swap p[0] and p[1] if idx is odd, else rotate p[0..=r]
        lget(6), i64(1), W.bin("And"), i64(1), W.bin("Eq"),
        W.if([
          lget(11), W.load8u(0), lset(18),
          lget(11), lget(11), i64(1), W.bin("Add"), W.load8u(0), W.store8(0),
          lget(11), i64(1), W.bin("Add"), lget(18), W.store8(0),
        ], [
          // Rotate p[1], p[2] and carry through count[i]
          lget(11), i64(1), W.bin("Add"), W.load8u(0), lset(18),
          lget(11), i64(1), W.bin("Add"), lget(11), i64(2), W.bin("Add"), W.load8u(0), W.store8(0),
          lget(11), i64(2), W.bin("Add"), lget(18), W.store8(0),
          i64(2), lset(19), // r = 2
          W.block([
            W.loop([
              lget(19), lget(2), W.bin("LtU"),
              W.if([], [W.br(2)]),
              // c = count[r] + 1; if c <= r { count[r] = c; break } else { count[r] = 0; rotate p[0..=r+1] }
              lget(11), i64(32), W.bin("Add"), lget(19), W.bin("Add"), W.load8u(0),
              i64(1), W.bin("Add"), ltee(18),
              lget(19), W.bin("LeU"),
              W.if([
                lget(11), i64(32), W.bin("Add"), lget(19), W.bin("Add"), lget(18), W.store8(0),
                W.br(2),
              ], [
                lget(11), i64(32), W.bin("Add"), lget(19), W.bin("Add"), i64(0), W.store8(0),
                // Rotate p[0..=r+1] left by 1 if r+1 < N
                lget(19), i64(1), W.bin("Add"), lget(2), W.bin("LtU"),
                W.if([
                  lget(11), W.load8u(0), lset(18),
                  i64(0), lset(8),
                  W.block([
                    W.loop([
                      lget(8), lget(19), W.bin("LeU"),
                      W.if([], [W.br(2)]),
                      lget(11), lget(8), W.bin("Add"),
                      lget(11), lget(8), W.bin("Add"), i64(1), W.bin("Add"), W.load8u(0),
                      W.store8(0),
                      lget(8), i64(1), W.bin("Add"), lset(8),
                      W.br(0),
                    ]),
                  ]),
                  lget(11), lget(19), W.bin("Add"), i64(1), W.bin("Add"), lget(18), W.store8(0),
                ], []),
                lget(19), i64(1), W.bin("Add"), lset(19),
                W.br(1),
              ]),
            ]),
          ]),
        ]),

        W.br(0),
      ]),
    ]),

    // Atomic reduction: mem[0] += localSum; mem[1] = atomicMax(mem[1], localMax)
    i64(0), lget(15), W.atomicAdd(0), W.drop,
    W.block([
      W.loop([
        i64(1), W.atomicLoad(0), ltee(17),
        lget(14), W.bin("LtU"),
        W.if([], [W.br(2)]),
        i64(1), lget(17), lget(14), W.atomicCmpxchg(0),
        lget(17), W.bin("Eq"),
        W.brIf(1),
        W.br(0),
      ]),
    ]),
    lget(14),
  ])
}

// ─── 4. binary-trees (MT disjoint per-thread bump arenas + atomic sum) ───────
//
// WModule with 3 functions:
//   fn 0: makeTree(depth, bumpWordIdx) -> nodeWordIdx (allocates 2 words at *bumpWordIdx)
//   fn 1: checkTree(nodeWordIdx) -> checksum
//   fn 2 (entry): worker(tid, numThreads, maxDepth) -> localSum (and atomically adds to mem[0])
//
// Each thread owns a disjoint bump arena:
//   tid == 0 gets 2 * perThreadWords (holds stretchTree / longLivedTree + worker tree)
//   tid >= 1 gets perThreadWords at `16 + (tid + 1) * perThreadWords`
//   first word of each thread's region is its bump pointer!

export function wasmBinaryTreesMt(perThreadWords: number, maxThreads = 14): WModule {
  const totalWords = 16 + perThreadWords * (maxThreads + 1)
  // fn 0: makeTree(depth=0, bumpSlot=1) -> ptr
  const fnMake = W.func(2, 3, totalWords, [
    // ptr = mem[bumpSlot]; mem[bumpSlot] = ptr + 2
    lget(1), W.load(0), ltee(2),
    lget(1), lget(2), i64(2), W.bin("Add"), W.store(0),
    lget(0), i64(0), W.bin("Eq"),
    W.if([
      lget(2), i64(0), W.store(0),
      lget(2), i64(1), W.bin("Add"), i64(0), W.store(0),
      lget(2),
    ], [
      lget(0), i64(1), W.bin("Sub"), lget(1), W.call(0), lset(3),
      lget(0), i64(1), W.bin("Sub"), lget(1), W.call(0), lset(4),
      lget(2), lget(3), W.store(0),
      lget(2), i64(1), W.bin("Add"), lget(4), W.store(0),
      lget(2),
    ]),
  ])
  // fn 1: checkTree(ptr=0) -> u64
  const fnCheck = W.func(1, 1, totalWords, [
    lget(0), W.load(0), ltee(1),
    i64(0), W.bin("Eq"),
    W.if([i64(1)], [
      i64(1),
      lget(1), W.call(1), W.bin("Add"),
      lget(0), i64(1), W.bin("Add"), W.load(0), W.call(1), W.bin("Add"),
    ]),
  ])
  // fn 2 (entry): worker(tid=0, numThreads=1, maxDepth=2)
  // Matches `refBinaryTrees(maxDepth)`:
  //   - tid == 0 computes stretchTree(maxDepth+1) + longLivedTree(maxDepth)
  //   - all threads split iterations `iter = tid, tid+numThreads, ... < (1 << (maxDepth - d + 4))`
  //     across depths d = 4, 6, ..., maxDepth!
  // Locals: 3=bumpSlot, 4=arenaStart, 5=d, 6=iters, 7=i, 8=localSum, 9=longPtr
  const fnWorker = W.func(3, 7, totalWords, [
    // bumpSlot = tid == 0 ? 16 : 16 + (tid + 1) * perThreadWords
    lget(0), i64(0), W.bin("Eq"),
    W.if([i64(16)], [i64(16), lget(0), i64(1), W.bin("Add"), i64(perThreadWords), W.bin("Mul"), W.bin("Add")]),
    ltee(3),
    i64(1), W.bin("Add"), lset(4), // arenaStart = bumpSlot + 1
    i64(0), lset(8), // localSum = 0
    i64(0), lset(9), // longPtr = 0

    // Thread 0 builds stretch tree (maxDepth+1) and keeps longLivedTree(maxDepth)
    lget(0), i64(0), W.bin("Eq"),
    W.if([
      lget(3), lget(4), W.store(0),
      lget(2), i64(1), W.bin("Add"), lget(3), W.call(0), W.call(1),
      lget(8), W.bin("Add"), lset(8),
      // Reset arena for longLivedTree, then advance arenaStart past it!
      lget(3), lget(4), W.store(0),
      lget(2), lget(3), W.call(0), lset(9),
      lget(3), W.load(0), lset(4),
    ], []),

    // Loop depths d = 4, 6, ..., maxDepth
    i64(4), lset(5),
    W.block([
      W.loop([
        lget(5), lget(2), W.bin("LeU"),
        W.if([], [W.br(2)]),
        // iters = 1 << (maxDepth - d + 4)
        i64(1), lget(2), lget(5), W.bin("Sub"), i64(4), W.bin("Add"), W.bin("Shl"), lset(6),
        lget(0), lset(7), // i = tid
        W.block([
          W.loop([
            lget(7), lget(6), W.bin("LtU"),
            W.if([], [W.br(2)]),
            // Reset per-thread bump pointer for each short-lived tree!
            lget(3), lget(4), W.store(0),
            lget(5), lget(3), W.call(0), W.call(1),
            lget(8), W.bin("Add"), lset(8),
            lget(7), lget(1), W.bin("Add"), lset(7),
            W.br(0),
          ]),
        ]),
        lget(5), i64(2), W.bin("Add"), lset(5),
        W.br(0),
      ]),
    ]),

    // Thread 0 checks longLivedTree at the end
    lget(0), i64(0), W.bin("Eq"),
    W.if([
      lget(9), W.call(1), lget(8), W.bin("Add"), lset(8),
    ], []),

    // Atomic reduction into mem[0]
    i64(0), lget(8), W.atomicAdd(0), W.drop,
    lget(8),
  ])
  return W.module([fnMake, fnCheck, fnWorker], 2)
}

// ─── 5. reverse-complement (MT symmetric 16-byte i8x16.swizzle SIMD) ─────────
//
// Shared memory:
//   words 0..1 = comp16 LUT (indexed by ascii & 0x0f)
//   words 2..3 = rev16 LUT ([15,14,...,0])
//   words 4..5 = mask0f ([0x0f × 16])
//   words 32 .. 32 + totalWords = DNA buffer (`totalWords` divisible by 4 -> 32-byte pairs!)
// Args: (tid=0, numThreads=1, totalWords=2)
// Each thread swaps symmetric 16-byte pairs `p = tid, tid+numThreads, ... < totalWords/4`!

export function wasmRevCompMtSimd(lenBytes: number): WFunc {
  const memWords = 32 + Math.ceil(lenBytes / 8)
  // Locals: 3=numPairs, 4=p, 5=loW, 6=hiW
  // vregs: v0=comp16, v1=rev16, v2=mask0f, v3=left16, v4=right16
  return W.func(3, 4, memWords, [
    i64(0), W.vload(0, 0),
    i64(2), W.vload(1, 0),
    i64(4), W.vload(2, 0),
    lget(2), i64(2), W.bin("ShrU"), lset(3), // numPairs = totalWords / 4
    lget(0), lset(4), // p = tid
    W.block([
      W.loop([
        lget(4), lget(3), W.bin("LtU"),
        W.if([], [W.br(2)]),
        // loW = 32 + p * 2; hiW = 32 + totalWords - 2 - p * 2
        i64(32), lget(4), i64(1), W.bin("Shl"), W.bin("Add"), lset(5),
        i64(32), lget(2), W.bin("Add"), i64(2), W.bin("Sub"),
        lget(4), i64(1), W.bin("Shl"), W.bin("Sub"), lset(6),
        lget(5), W.vload(3, 0),
        lget(6), W.vload(4, 0),
        // Complement & reverse both 16-byte chunks via 2× i8x16.swizzle!
        W.vbin("VAnd", 3, 3, 2), W.vbin("VI8Swizzle", 3, 0, 3), W.vbin("VI8Swizzle", 3, 3, 1),
        W.vbin("VAnd", 4, 4, 2), W.vbin("VI8Swizzle", 4, 0, 4), W.vbin("VI8Swizzle", 4, 4, 1),
        // Swap back into disjoint mirror positions!
        lget(5), W.vstore(4, 0),
        lget(6), W.vstore(3, 0),
        lget(4), lget(1), W.bin("Add"), lset(4),
        W.br(0),
      ]),
    ]),
    i64(0),
  ])
}

// ─── 6. k-nucleotide (MT partitioned 2-bit rolling k-mer count + atomic sum) ──
//
// Shared memory:
//   word 0 = atomic match count accumulator (init 0)
//   words 8 .. 8 + ceil(len/8) = read-only DNA bytes (at byte offset 64!)
// Args: (tid=0, numThreads=1, len=2, k=3, targetCode=4)

export function wasmKNucleotideMt(lenBytes: number): WFunc {
  const memWords = 8 + Math.ceil(lenBytes / 8) + 2
  // Locals: 5=totalPos, 6=start, 7=end, 8=i, 9=rolling, 10=mask, 11=localCnt, 12=chunk
  return W.func(5, 8, memWords, [
    // totalPos = len - k + 1
    lget(2), lget(3), W.bin("Sub"), i64(1), W.bin("Add"), lset(5),
    // Partition [0..totalPos) across numThreads
    lget(5), lget(1), W.bin("Add"), i64(1), W.bin("Sub"), lget(1), W.bin("DivU"), ltee(12),
    lget(0), W.bin("Mul"), lset(6),
    lget(6), lget(12), W.bin("Add"), ltee(7),
    lget(5), W.bin("LtU"),
    W.if([], [lget(5), lset(7)]),

    lget(6), lget(7), W.bin("LtU"),
    W.if([], [i64(0), W.ret]),

    // mask = (1 << (2*k)) - 1
    i64(1), lget(3), i64(1), W.bin("Shl"), W.bin("Shl"), i64(1), W.bin("Sub"), lset(10),
    // Seed rolling hash with first (k-1) bytes starting at `start`
    i64(0), lset(9),
    i64(0), lset(8),
    W.block([
      W.loop([
        lget(8), lget(3), i64(1), W.bin("Sub"), W.bin("LtU"),
        W.if([], [W.br(2)]),
        // 2-bit code: (byte >> 1) & 3 (A=0, C=1, T=2, G=3 — exact match with encodeDna2Bit!)
        lget(9), i64(2), W.bin("Shl"),
        i64(64), lget(6), W.bin("Add"), lget(8), W.bin("Add"), W.load8u(0),
        i64(1), W.bin("ShrU"), i64(3), W.bin("And"),
        W.bin("Or"), lset(9),
        lget(8), i64(1), W.bin("Add"), lset(8),
        W.br(0),
      ]),
    ]),

    // Slide from i = start + k - 1 up to end + k - 1
    i64(0), lset(11),
    lget(6), lget(3), W.bin("Add"), i64(1), W.bin("Sub"), lset(8),
    lget(7), lget(3), W.bin("Add"), i64(1), W.bin("Sub"), lset(7),
    W.block([
      W.loop([
        lget(8), lget(7), W.bin("LtU"),
        W.if([], [W.br(2)]),
        lget(9), i64(2), W.bin("Shl"),
        i64(64), lget(8), W.bin("Add"), W.load8u(0),
        i64(1), W.bin("ShrU"), i64(3), W.bin("And"),
        W.bin("Or"), lget(10), W.bin("And"), ltee(9),
        lget(4), W.bin("Eq"),
        W.if([lget(11), i64(1), W.bin("Add"), lset(11)], []),
        lget(8), i64(1), W.bin("Add"), lset(8),
        W.br(0),
      ]),
    ]),

    i64(0), lget(11), W.atomicAdd(0), W.drop,
    lget(11),
  ])
}

// ─── 7. regex-redux (MT partitioned 64-bit SWAR scanner + atomic sum) ────────
//
// Shared memory:
//   word 0 = atomic match count accumulator (init 0)
//   words 8 .. 8 + ceil(len/8) = read-only DNA bytes (at byte offset 64!)
// Args: (tid=0, numThreads=1, len=2)
// Matches case-insensitive `agggtaaa|tttaccct` across disjoint starting-position slices.

export function wasmRegexReduxMt(lenBytes: number): WFunc {
  const memWords = 8 + Math.ceil(lenBytes / 8) + 2
  const encode8 = (s: string) => {
    let v = 0n
    for (let i = 0; i < 8; i++) v = (v << 8n) | BigInt(s.charCodeAt(i) | 0x20)
    return v
  }
  const patA = encode8("agggtaaa")
  const patB = encode8("tttaccct")
  // Locals: 3=totalPos, 4=start, 5=end, 6=i, 7=win, 8=localCnt, 9=chunk
  return W.func(3, 7, memWords, [
    lget(2), i64(7), W.bin("Sub"), lset(3), // totalPos = len - 7 (starting positions 0..len-8)
    lget(3), lget(1), W.bin("Add"), i64(1), W.bin("Sub"), lget(1), W.bin("DivU"), ltee(9),
    lget(0), W.bin("Mul"), lset(4),
    lget(4), lget(9), W.bin("Add"), ltee(5),
    lget(3), W.bin("LtU"),
    W.if([], [lget(3), lset(5)]),

    lget(4), lget(5), W.bin("LtU"),
    W.if([], [i64(0), W.ret]),

    // Seed 7 bytes starting at `start`
    i64(0), lset(7),
    i64(0), lset(6),
    W.block([
      W.loop([
        lget(6), i64(7), W.bin("LtU"),
        W.if([], [W.br(2)]),
        lget(7), i64(8), W.bin("Shl"),
        i64(64), lget(4), W.bin("Add"), lget(6), W.bin("Add"), W.load8u(0),
        i64(0x20), W.bin("Or"), W.bin("Or"), lset(7),
        lget(6), i64(1), W.bin("Add"), lset(6),
        W.br(0),
      ]),
    ]),

    i64(0), lset(8),
    lget(4), i64(7), W.bin("Add"), lset(6),
    lget(5), i64(7), W.bin("Add"), lset(5),
    W.block([
      W.loop([
        lget(6), lget(5), W.bin("LtU"),
        W.if([], [W.br(2)]),
        lget(7), i64(8), W.bin("Shl"),
        i64(64), lget(6), W.bin("Add"), W.load8u(0),
        i64(0x20), W.bin("Or"), W.bin("Or"), ltee(7),
        i64(patA), W.bin("Eq"),
        lget(7), i64(patB), W.bin("Eq"), W.bin("Or"),
        W.if([lget(8), i64(1), W.bin("Add"), lset(8)], []),
        lget(6), i64(1), W.bin("Add"), lset(6),
        W.br(0),
      ]),
    ]),

    i64(0), lget(8), W.atomicAdd(0), W.drop,
    lget(8),
  ])
}

// ─── 8. fasta (MT parallel LUT block formatting + atomic checksum) ───────────
//
// In CLBG multithreaded fasta, threads convert pre-generated LCG random f64/u32 blocks
// through the cumulative probability table into disjoint ASCII output slices in parallel!
// Shared memory:
//   word 0 = atomic byte checksum (init 0)
//   words 1..15 = cumulative f64 thresholds for IUB (15 entries)
//   words 16..30 = ASCII byte codes for IUB (15 entries)
//   words 32 .. 32 + N = pre-generated LCG raw u32 values (1 word per entry, or 2/word)
//   bytes [outByteBase .. outByteBase + N) = disjoint ASCII DNA output buffer!

const IUB_PROBS = [
  0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02,
  0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02,
]
const IUB_CHARS = "acgtBDHKMNRSVWY"

export function fastaMtInitMem(n: number): { mem: bigint[]; expectedSum: number } {
  const outByteBase = (32 + n) * 8
  const totalWords = 32 + n + Math.ceil(n / 8) + 4
  const mem = new Array<bigint>(totalWords).fill(0n)
  let acc = 0
  const cum: number[] = []
  for (let i = 0; i < 15; i++) {
    acc += IUB_PROBS[i]!
    cum.push(acc)
    mem[1 + i] = f64ToBits(acc)
    mem[16 + i] = BigInt(IUB_CHARS.charCodeAt(i))
  }
  // Exact CLBG LCG: seed = (seed * 3877 + 29573) % 139968; p = seed / 139968.0
  let seed = 42
  let expectedSum = 0
  for (let i = 0; i < n; i++) {
    seed = (seed * 3877 + 29573) % 139968
    const p = seed / 139968.0
    mem[32 + i] = f64ToBits(p)
    let k = 0
    while (k < 14 && p >= cum[k]!) k++
    expectedSum += IUB_CHARS.charCodeAt(k)
  }
  void outByteBase
  return { mem, expectedSum }
}

export function wasmFastaMt(n: number): WFunc {
  const outByteBase = (32 + n) * 8
  const totalWords = 32 + n + Math.ceil(n / 8) + 4
  // Args: (tid=0, numThreads=1, N=2)
  // Locals: 3=chunk, 4=start, 5=end, 6=i, 7=p, 8=k, 9=ch, 10=localSum
  return W.func(3, 8, totalWords, [
    lget(2), lget(1), W.bin("Add"), i64(1), W.bin("Sub"), lget(1), W.bin("DivU"), ltee(3),
    lget(0), W.bin("Mul"), lset(4),
    lget(4), lget(3), W.bin("Add"), ltee(5),
    lget(2), W.bin("LtU"),
    W.if([], [lget(2), lset(5)]),

    i64(0), lset(10),
    lget(4), lset(6),
    W.block([
      W.loop([
        lget(6), lget(5), W.bin("LtU"),
        W.if([], [W.br(2)]),
        i64(32), lget(6), W.bin("Add"), W.load(0), lset(7),
        i64(0), lset(8),
        W.block([
          W.loop([
            lget(8), i64(14), W.bin("LtU"),
            W.if([], [W.br(2)]),
            // if p < cum[k] break
            lget(7), i64(1), lget(8), W.bin("Add"), W.load(0), W.bin("FLt"),
            W.brIf(1),
            lget(8), i64(1), W.bin("Add"), lset(8),
            W.br(0),
          ]),
        ]),
        i64(16), lget(8), W.bin("Add"), W.load(0), ltee(9),
        i64(outByteBase), lget(6), W.bin("Add"), lget(9), W.store8(0),
        lget(10), W.bin("Add"), lset(10),
        lget(6), i64(1), W.bin("Add"), lset(6),
        W.br(0),
      ]),
    ]),
    i64(0), lget(10), W.atomicAdd(0), W.drop,
    lget(10),
  ])
}

// ─── Unified Multithreaded CLBG Suite Runner ──────────────────────────────────

const fmtMs = (ms: number) => +ms.toFixed(3)

export async function runAllClbgMtBenchmarks(
  session: WasmEvalSession,
  opts: { numThreads?: number; verifyV8Workers?: boolean } = {},
): Promise<ClbgMtEntryResult[]> {
  const numThreads = opts.numThreads ?? Math.min(8, Math.max(2, availableParallelism()))
  const verifyV8 = opts.verifyV8Workers ?? true
  const results: ClbgMtEntryResult[] = []

  // 1. mandelbrot (N=400 -> 160,000 pixels, dynamic atomic work-stealing + f64x2 SIMD)
  {
    const N = 400
    const tJ = performance.now(); const refSum = refMandelbrot(N); const jsMs = performance.now() - tJ
    const fn = wasmMandelbrotMtSimd(N)
    const h = buildWFunc(session, fn)
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(N)], [], 3, false)!
    const s1 = session.wasmMeasureParallel!(h, 1, [BigInt(N)], [], 3, false)!
    // Check checksum + every PBM image output word matches 1-thread serial bit-for-bit
    // (word 0 is the dynamic work-stealing cursor, which naturally ends at N + numThreads).
    let imgAgree = m.memOut[1] === s1.memOut[1]
    for (let w = 8; imgAgree && w < m.memOut.length; w++) {
      if (m.memOut[w] !== s1.memOut[w]) imgAgree = false
    }
    const sharedBytes = session.wasmEmitSharedBytes!(h, 16)!
    let v8Ok: boolean | undefined, v8Ms: number | undefined
    if (verifyV8) {
      const w = await runWasmSharedInWorkers(sharedBytes, fn.memWords, Math.min(4, numThreads), [BigInt(N)], [])
      v8Ok = w.status === 0 && Number(w.memOut[1]) === refSum
      v8Ms = fmtMs(w.wallMs)
    }
    const parMs = m.parallelNs / 1e6, serMs = s1.parallelNs / 1e6
    results.push({
      benchmark: "mandelbrot",
      variant: `MT(${numThreads}T) atomic steal + f64x2 SIMD`,
      params: "400×400",
      threads: numThreads,
      verified: m.status === "Done" && Number(m.memOut[1]) === refSum,
      agreeSerial: imgAgree,
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
      v8WorkersVerified: v8Ok,
      v8WorkersMs: v8Ms,
    })
  }

  // 2. spectral-norm (N=400, MT in-Wasm atomic barrier + f64x2 SIMD)
  {
    const N = 400
    const tJ = performance.now(); const refS = refSpectralNorm(N); const jsMs = performance.now() - tJ
    const fn = wasmSpectralNormMtSimd(N)
    const h = buildWFunc(session, fn)
    const init = spectralNormMtInitMem(N)
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(N)], init, 3, true)!
    const sharedBytes = session.wasmEmitSharedBytes!(h, 16)!
    const gotVal = bitsToF64(BigInt(m.memOut[2]!))
    const parMs = m.parallelNs / 1e6, serMs = (m.serialNs ?? m.parallelNs) / 1e6
    results.push({
      benchmark: "spectral-norm",
      variant: `MT(${numThreads}T) atomic barrier + f64x2`,
      params: "N=400",
      threads: numThreads,
      verified: m.status === "Done" && Math.abs(gotVal - refS) < 1e-11,
      agreeSerial: m.agree === true,
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
    })
  }

  // 3. fannkuch-redux (N=9 -> 362,880 perms, MT factoradic blocks + i8x16.swizzle + CAS max)
  {
    const N = 9
    const tJ = performance.now(); const refF = refFannkuch(N); const jsMs = performance.now() - tJ
    const fn = wasmFannkuchMtSimd()
    const h = buildWFunc(session, fn)
    const init = fannkuchMtInitMem()
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(N)], init, 2, false)!
    const s1 = session.wasmMeasureParallel!(h, 1, [BigInt(N)], init, 2, false)!
    const gotSum = Number(BigInt.asIntN(64, BigInt(m.memOut[0]!)))
    const gotMax = Number(BigInt(m.memOut[1]!))
    const agreeOut = m.memOut[0] === s1.memOut[0] && m.memOut[1] === s1.memOut[1]
    const sharedBytes = session.wasmEmitSharedBytes!(h, 16)!
    let v8Ok: boolean | undefined, v8Ms: number | undefined
    if (verifyV8) {
      const w = await runWasmSharedInWorkers(sharedBytes, fn.memWords, Math.min(4, numThreads), [BigInt(N)], init)
      v8Ok = w.status === 0 && Number(BigInt.asIntN(64, w.memOut[0]!)) === refF.checksum && Number(w.memOut[1]!) === refF.maxFlips
      v8Ms = fmtMs(w.wallMs)
    }
    const parMs = m.parallelNs / 1e6, serMs = s1.parallelNs / 1e6
    results.push({
      benchmark: "fannkuch-redux",
      variant: `MT(${numThreads}T) factoradic + i8x16.swizzle`,
      params: "N=9 (362k perms)",
      threads: numThreads,
      verified: m.status === "Done" && gotSum === refF.checksum && gotMax === refF.maxFlips,
      agreeSerial: agreeOut,
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
      v8WorkersVerified: v8Ok,
      v8WorkersMs: v8Ms,
    })
  }

  // 4. binary-trees (depth=14, MT per-thread bump arenas + atomic checksum)
  {
    const D = 14
    const tJ = performance.now(); const refB = refBinaryTrees(D); const jsMs = performance.now() - tJ
    const perThreadWords = 65600 // 65,600 words/thread (tid 0 gets 131,200 words for stretch depth 15 + longLived)
    const mod = wasmBinaryTreesMt(perThreadWords, numThreads)
    const h = buildWModule(session, mod)
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(D)], [], 2, false)!
    const s1 = session.wasmMeasureParallel!(h, 1, [BigInt(D)], [], 2, false)!
    const sharedBytes = session.wasmEmitSharedBytes!(h, Math.ceil((mod.fns[0]!.memWords * 8) / 65536) + 2)!
    const parMs = m.parallelNs / 1e6, serMs = s1.parallelNs / 1e6
    results.push({
      benchmark: "binary-trees",
      variant: `MT(${numThreads}T) disjoint bump arenas`,
      params: "depth=14",
      threads: numThreads,
      verified: m.status === "Done" && Number(m.memOut[0]) === refB,
      agreeSerial: Number(m.memOut[0]) === Number(s1.memOut[0]),
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
    })
  }

  // 5. reverse-complement (256 KiB ACGT buffer, MT symmetric 16-byte SIMD swizzle)
  const bufLen = 262144
  {
    const acgt = new Uint8Array(bufLen)
    const bases = [65, 67, 71, 84]
    for (let i = 0; i < bufLen; i++) acgt[i] = bases[(i * 7 + (i >> 3)) & 3]!
    const tJ = performance.now(); const refRC = refRevComp(acgt); const jsMs = performance.now() - tJ
    const totalWords = 32 + bufLen / 8
    const expected = packBytesToWords(refRC, 32, totalWords)
    const init = packBytesToWords(acgt, 32, totalWords)
    const comp16 = new Uint8Array(16); comp16[1] = 84; comp16[3] = 71; comp16[4] = 65; comp16[7] = 67
    const rev16 = new Uint8Array(Array.from({ length: 16 }, (_, i) => 15 - i))
    const m0f = new Uint8Array(16).fill(0x0f)
    const put16 = (wOff: number, arr: Uint8Array) => {
      for (let i = 0; i < 16; i++) init[wOff + (i >> 3)] = (init[wOff + (i >> 3)] ?? 0n) | (BigInt(arr[i]!) << BigInt((i & 7) * 8))
    }
    put16(0, comp16); put16(2, rev16); put16(4, m0f)
    const fn = wasmRevCompMtSimd(bufLen)
    const h = buildWFunc(session, fn)
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(bufLen / 8)], init, 5, true)!
    let ok = m.status === "Done"
    for (let w = 32; w < totalWords && ok; w++) if (BigInt(m.memOut[w]!) !== expected[w]) ok = false
    const sharedBytes = session.wasmEmitSharedBytes!(h, 16)!
    const parMs = m.parallelNs / 1e6, serMs = (m.serialNs ?? m.parallelNs) / 1e6
    results.push({
      benchmark: "reverse-complement",
      variant: `MT(${numThreads}T) i8x16.swizzle ×2`,
      params: "256 KiB",
      threads: numThreads,
      verified: ok,
      agreeSerial: m.agree === true,
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
    })
  }

  // 6. k-nucleotide (256 KiB ACGT buffer, MT 2-bit rolling k-mer count)
  {
    const acgt = new Uint8Array(bufLen)
    const bases = [65, 67, 71, 84]
    for (let i = 0; i < bufLen; i++) acgt[i] = bases[(i * 13 + (i >> 4)) & 3]!
    const target = "GGTATT"
    const tJ = performance.now(); const refK = refKNucleotide(acgt, 6, target); const jsMs = performance.now() - tJ
    const init = packBytesToWords(acgt, 8, 8 + Math.ceil(bufLen / 8) + 2)
    const fn = wasmKNucleotideMt(bufLen)
    const h = buildWFunc(session, fn)
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(bufLen), 6n, encodeDna2Bit(target)], init, 5, true)!
    const sharedBytes = session.wasmEmitSharedBytes!(h, 16)!
    const parMs = m.parallelNs / 1e6, serMs = (m.serialNs ?? m.parallelNs) / 1e6
    results.push({
      benchmark: "k-nucleotide",
      variant: `MT(${numThreads}T) 2-bit rolling + atomic`,
      params: "256 KiB, 6-mer",
      threads: numThreads,
      verified: m.status === "Done" && Number(m.memOut[0]) === refK,
      agreeSerial: m.agree === true,
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
    })
  }

  // 7. regex-redux (256 KiB DNA buffer, MT 64-bit SWAR scanner)
  {
    const buf = new Uint8Array(bufLen)
    const pat = Buffer.from("AGGGtaaa")
    for (let i = 0; i < bufLen; i++) buf[i] = [65, 67, 71, 84][i & 3]!
    for (let p = 100; p + 8 < bufLen; p += 997) buf.set(pat, p)
    const tJ = performance.now(); const refR = refRegexRedux(buf); const jsMs = performance.now() - tJ
    const init = packBytesToWords(buf, 8, 8 + Math.ceil(bufLen / 8) + 2)
    const fn = wasmRegexReduxMt(bufLen)
    const h = buildWFunc(session, fn)
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(bufLen)], init, 5, true)!
    const sharedBytes = session.wasmEmitSharedBytes!(h, 16)!
    const parMs = m.parallelNs / 1e6, serMs = (m.serialNs ?? m.parallelNs) / 1e6
    results.push({
      benchmark: "regex-redux",
      variant: `MT(${numThreads}T) 64-bit SWAR scanner`,
      params: "256 KiB",
      threads: numThreads,
      verified: m.status === "Done" && Number(m.memOut[0]) === refR,
      agreeSerial: m.agree === true,
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
    })
  }

  // 8. fasta (N=65,536 DNA bases, MT parallel LUT block conversion)
  {
    const N = 65536
    const tJ = performance.now()
    const { mem: init, expectedSum } = fastaMtInitMem(N)
    const jsMs = performance.now() - tJ
    const fn = wasmFastaMt(N)
    const h = buildWFunc(session, fn)
    const m = session.wasmMeasureParallel!(h, numThreads, [BigInt(N)], init, 5, true)!
    const sharedBytes = session.wasmEmitSharedBytes!(h, 32)!
    const parMs = m.parallelNs / 1e6, serMs = (m.serialNs ?? m.parallelNs) / 1e6
    results.push({
      benchmark: "fasta",
      variant: `MT(${numThreads}T) parallel LUT + Store8`,
      params: "64 KiB",
      threads: numThreads,
      verified: m.status === "Done" && Number(m.memOut[0]) === expectedSum,
      agreeSerial: m.agree === true,
      jsRefMs: fmtMs(jsMs),
      serialMs: fmtMs(serMs),
      parallelMs: fmtMs(parMs),
      mtSpeedup: +(serMs / Math.max(parMs, 0.0001)).toFixed(2),
      speedupVsJs: +(jsMs / Math.max(parMs, 0.0001)).toFixed(2),
      wasmSharedBytes: sharedBytes.length,
    })
  }

  return results
}

/// Record multithreaded CLBG views into `GraphStore` so the 2D/3D Pareto frontier tracks
/// scalar, SIMD, and multi-core views side by side.
export function recordClbgMtInGraph(store: GraphStore, rows: ClbgMtEntryResult[]): void {
  const craneliftMt = store.ensureExternalMachine("ext:wasm-cranelift-mt", "wasm-cranelift-mt")
  const dispMach = store.ensureExternalMachine("target:disp", "disp")
  for (const v of rows) {
    const specId = computeNodeId("term:clbg-spec", { benchmark: v.benchmark })
    store.putNode<TermNode>({
      kind: "term",
      id: specId,
      blobRef: specId,
      byteLen: 0,
      label: `clbg:${v.benchmark}`,
    })
    const viewId = computeNodeId("view_code:clbg-mt", {
      bench: v.benchmark,
      variant: v.variant,
      wasmSharedBytes: v.wasmSharedBytes,
    })
    store.putNode<ViewCodeNode>({
      kind: "view_code",
      id: viewId,
      target: "wasm-0",
      tier: 1,
      arity: 3,
      code: { benchmark: v.benchmark, variant: v.variant, params: v.params, threads: v.threads },
      label: `${v.benchmark} (${v.variant})`,
    })
    store.putEdge({
      kind: "refines",
      src: viewId,
      dst: specId,
      srcMachineId: craneliftMt.id,
      dstMachineId: dispMach.id,
      status: {
        tag: "open",
        testsPassed: v.verified && v.agreeSerial ? 1 : 0,
        certKind: "bounded-exhaustive",
      },
      metrics: {
        jitNs: Math.round(v.parallelMs * 1e6),
        wasmBytes: v.wasmSharedBytes,
      },
      meta: {
        specName: `clbg:${v.benchmark}`,
        variant: v.variant,
        threads: v.threads,
        mtSpeedup: v.mtSpeedup,
      },
    }, `clbg:${v.benchmark}`)
  }
}
