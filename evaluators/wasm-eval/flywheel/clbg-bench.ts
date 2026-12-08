/// Single-threaded Computer Language Benchmarks Game (CLBG) suite on Disp's Wasm-0/1 + f64 + SIMD
/// (`v128`) engine (`evaluators/wasm-eval`), recording Pareto-frontier views into `GraphStore`.
///
/// Covers all 10 CLBG algorithms single-threaded:
///   1. n-body            (scalar f64 vs f64x2 SIMD)
///   2. mandelbrot        (scalar f64 vs f64x2 SIMD + i64x2.bitmask)
///   3. spectral-norm     (scalar f64 vs f64x2 SIMD)
///   4. fannkuch-redux    (scalar byte-array vs i8x16.swizzle 1-op prefix-flip SIMD)
///   5. binary-trees      (linear-memory bump-allocated WModule + Disp hash-consed WTModule)
///   6. fasta             (LCG PRNG + f64 cumulative lookup + Store8)
///   7. reverse-complement (scalar byte LUT vs i8x16.swizzle 16-byte SIMD)
///   8. k-nucleotide      (2-bit packing + linear-memory open-addressing hash table)
///   9. pidigits          (multi-limb base-1e9 spigot in linear memory)
///  10. regex-redux       (compiled byte-DFA scanner over DNA buffer)

import { performance } from "node:perf_hooks"
import type { WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { computeNodeId, type GraphStore } from "../../../src/graph/store.js"
import type { TermNode, ViewCodeNode } from "../../../src/graph/types.js"
import { W, buildWFunc, buildWModule, f64ToBits, bitsToF64, type WFunc, type WInstr, type WModule } from "./ast.js"

// ─── Small readable Wasm builder helpers ───────────────────────────────────────

const lget = W.lget
const lset = W.lset
const ltee = W.ltee
const i64 = (n: number | bigint) => W.const(n)
const f64 = (x: number) => W.f64(x)

// ─── 1. n-body (5-body solar system symplectic integrator) ─────────────────────

const PI = 3.141592653589793
const SOLAR_MASS = 4 * PI * PI
const DAYS_PER_YEAR = 365.24

export const NBODY_INIT_BODIES = [
  // sun (vx, vy, vz adjusted below to zero total momentum)
  { x: 0, y: 0, z: 0, vx: 0, vy: 0, vz: 0, m: SOLAR_MASS },
  // jupiter
  {
    x: 4.84143144246472090e+00, y: -1.16032004402742839e+00, z: -1.03622044471123109e-01,
    vx: 1.66007664274403694e-03 * DAYS_PER_YEAR, vy: 7.69901118419740425e-03 * DAYS_PER_YEAR, vz: -6.90460016972063023e-05 * DAYS_PER_YEAR,
    m: 9.54791938424326609e-04 * SOLAR_MASS,
  },
  // saturn
  {
    x: 8.34336671824457987e+00, y: 4.12479856412430479e+00, z: -4.03523417114321381e-01,
    vx: -2.76742510726862411e-03 * DAYS_PER_YEAR, vy: 4.99852801234917238e-03 * DAYS_PER_YEAR, vz: 2.30417297573763929e-05 * DAYS_PER_YEAR,
    m: 2.85885980666130812e-04 * SOLAR_MASS,
  },
  // uranus
  {
    x: 1.28943695621391310e+01, y: -1.51111514016986312e+01, z: -2.23307578892655734e-01,
    vx: 2.96460137564761618e-03 * DAYS_PER_YEAR, vy: 2.37847173959480950e-03 * DAYS_PER_YEAR, vz: -2.96589568540237556e-05 * DAYS_PER_YEAR,
    m: 4.36624404335156298e-05 * SOLAR_MASS,
  },
  // neptune
  {
    x: 1.53796971148509165e+01, y: -2.59193146099879641e+01, z: 1.79258772950371181e-01,
    vx: 2.68067772490389322e-03 * DAYS_PER_YEAR, vy: 1.62824170038242295e-03 * DAYS_PER_YEAR, vz: -9.51592254519715870e-05 * DAYS_PER_YEAR,
    m: 5.15138902046611451e-05 * SOLAR_MASS,
  },
]

/// Pack 5 bodies into 40 u64 words (stride 8 words per body: x, y, z, vx, vy, vz, m, 0) with momentum offset applied.
export function nbodyInitMem(): bigint[] {
  const bodies = NBODY_INIT_BODIES.map(b => ({ ...b }))
  let px = 0, py = 0, pz = 0
  for (const b of bodies) { px += b.vx * b.m; py += b.vy * b.m; pz += b.vz * b.m }
  bodies[0]!.vx = -px / SOLAR_MASS
  bodies[0]!.vy = -py / SOLAR_MASS
  bodies[0]!.vz = -pz / SOLAR_MASS
  const mem: bigint[] = new Array(40).fill(0n)
  for (let i = 0; i < 5; i++) {
    const b = bodies[i]!
    const off = i * 8
    mem[off + 0] = f64ToBits(b.x)
    mem[off + 1] = f64ToBits(b.y)
    mem[off + 2] = f64ToBits(b.z)
    mem[off + 3] = f64ToBits(b.vx)
    mem[off + 4] = f64ToBits(b.vy)
    mem[off + 5] = f64ToBits(b.vz)
    mem[off + 6] = f64ToBits(b.m)
  }
  return mem
}

/// Pure JS reference oracle for n-body (advances `steps` with dt=0.01, returns total energy).
export function refNbody(steps: number): number {
  const bodies = NBODY_INIT_BODIES.map(b => ({ ...b }))
  let px = 0, py = 0, pz = 0
  for (const b of bodies) { px += b.vx * b.m; py += b.vy * b.m; pz += b.vz * b.m }
  bodies[0]!.vx = -px / SOLAR_MASS
  bodies[0]!.vy = -py / SOLAR_MASS
  bodies[0]!.vz = -pz / SOLAR_MASS
  const dt = 0.01
  for (let s = 0; s < steps; s++) {
    for (let i = 0; i < 5; i++) {
      const bi = bodies[i]!
      for (let j = i + 1; j < 5; j++) {
        const bj = bodies[j]!
        const dx = bi.x - bj.x, dy = bi.y - bj.y, dz = bi.z - bj.z
        const d2 = dx * dx + dy * dy + dz * dz
        const mag = dt / (d2 * Math.sqrt(d2))
        bi.vx -= dx * bj.m * mag; bi.vy -= dy * bj.m * mag; bi.vz -= dz * bj.m * mag
        bj.vx += dx * bi.m * mag; bj.vy += dy * bi.m * mag; bj.vz += dz * bi.m * mag
      }
    }
    for (let i = 0; i < 5; i++) {
      const b = bodies[i]!
      b.x += dt * b.vx; b.y += dt * b.vy; b.z += dt * b.vz
    }
  }
  let e = 0
  for (let i = 0; i < 5; i++) {
    const bi = bodies[i]!
    e += 0.5 * bi.m * (bi.vx * bi.vx + bi.vy * bi.vy + bi.vz * bi.vz)
    for (let j = i + 1; j < 5; j++) {
      const bj = bodies[j]!
      const dx = bi.x - bj.x, dy = bi.y - bj.y, dz = bi.z - bj.z
      e -= (bi.m * bj.m) / Math.sqrt(dx * dx + dy * dy + dz * dz)
    }
  }
  return e
}

function nbodyEnergyCode(locE: number, locI: number, locJ: number, locDx: number, locDy: number, locDz: number): WInstr[] {
  return [
    f64(0), lset(locE),
    i64(0), lset(locI),
    W.block([W.loop([
      lget(locI), i64(40), W.bin("LtU"), W.if([], [W.br(2)]),
      // e += 0.5 * m * (vx^2 + vy^2 + vz^2)
      lget(locE),
      f64(0.5), lget(locI), W.load(6), W.bin("FMul"),
      lget(locI), W.load(3), lget(locI), W.load(3), W.bin("FMul"),
      lget(locI), W.load(4), lget(locI), W.load(4), W.bin("FMul"), W.bin("FAdd"),
      lget(locI), W.load(5), lget(locI), W.load(5), W.bin("FMul"), W.bin("FAdd"),
      W.bin("FMul"), W.bin("FAdd"), lset(locE),
      // j = i + 8
      lget(locI), i64(8), W.bin("Add"), lset(locJ),
      W.block([W.loop([
        lget(locJ), i64(40), W.bin("LtU"), W.if([], [W.br(2)]),
        lget(locI), W.load(0), lget(locJ), W.load(0), W.bin("FSub"), lset(locDx),
        lget(locI), W.load(1), lget(locJ), W.load(1), W.bin("FSub"), lset(locDy),
        lget(locI), W.load(2), lget(locJ), W.load(2), W.bin("FSub"), lset(locDz),
        lget(locE),
        lget(locI), W.load(6), lget(locJ), W.load(6), W.bin("FMul"),
        lget(locDx), lget(locDx), W.bin("FMul"),
        lget(locDy), lget(locDy), W.bin("FMul"), W.bin("FAdd"),
        lget(locDz), lget(locDz), W.bin("FMul"), W.bin("FAdd"),
        W.un("FSqrt"), W.bin("FDiv"), W.bin("FSub"), lset(locE),
        lget(locJ), i64(8), W.bin("Add"), lset(locJ),
        W.br(0),
      ])]),
      lget(locI), i64(8), W.bin("Add"), lset(locI),
      W.br(0),
    ])]),
    lget(locE),
  ]
}

/// Scalar f64 n-body: arg0 = steps, mem = 40 words (5 bodies × 8 words), returns f64 bits of final energy.
export function wasmNbodyScalar(): WFunc {
  // locals: 0=steps, 1=s, 2=i(off), 3=j(off), 4=dx, 5=dy, 6=dz, 7=mag, 8=e
  const dt = 0.01
  return W.func(1, 8, 40, [
    i64(0), lset(1),
    W.block([W.loop([
      lget(1), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      i64(0), lset(2),
      W.block([W.loop([
        lget(2), i64(40), W.bin("LtU"), W.if([], [W.br(2)]),
        lget(2), i64(8), W.bin("Add"), lset(3),
        W.block([W.loop([
          lget(3), i64(40), W.bin("LtU"), W.if([], [W.br(2)]),
          lget(2), W.load(0), lget(3), W.load(0), W.bin("FSub"), lset(4),
          lget(2), W.load(1), lget(3), W.load(1), W.bin("FSub"), lset(5),
          lget(2), W.load(2), lget(3), W.load(2), W.bin("FSub"), lset(6),
          // d2 = dx*dx + dy*dy + dz*dz; mag = dt / (d2 * sqrt(d2))
          f64(dt),
          lget(4), lget(4), W.bin("FMul"),
          lget(5), lget(5), W.bin("FMul"), W.bin("FAdd"),
          lget(6), lget(6), W.bin("FMul"), W.bin("FAdd"),
          ltee(7), lget(7), W.un("FSqrt"), W.bin("FMul"),
          W.bin("FDiv"), lset(7),
          // bi.v -= d * bj.m * mag
          lget(2), lget(2), W.load(3), lget(4), lget(3), W.load(6), W.bin("FMul"), lget(7), W.bin("FMul"), W.bin("FSub"), W.store(3),
          lget(2), lget(2), W.load(4), lget(5), lget(3), W.load(6), W.bin("FMul"), lget(7), W.bin("FMul"), W.bin("FSub"), W.store(4),
          lget(2), lget(2), W.load(5), lget(6), lget(3), W.load(6), W.bin("FMul"), lget(7), W.bin("FMul"), W.bin("FSub"), W.store(5),
          // bj.v += d * bi.m * mag
          lget(3), lget(3), W.load(3), lget(4), lget(2), W.load(6), W.bin("FMul"), lget(7), W.bin("FMul"), W.bin("FAdd"), W.store(3),
          lget(3), lget(3), W.load(4), lget(5), lget(2), W.load(6), W.bin("FMul"), lget(7), W.bin("FMul"), W.bin("FAdd"), W.store(4),
          lget(3), lget(3), W.load(5), lget(6), lget(2), W.load(6), W.bin("FMul"), lget(7), W.bin("FMul"), W.bin("FAdd"), W.store(5),
          lget(3), i64(8), W.bin("Add"), lset(3),
          W.br(0),
        ])]),
        lget(2), i64(8), W.bin("Add"), lset(2),
        W.br(0),
      ])]),
      // position update
      i64(0), lset(2),
      W.block([W.loop([
        lget(2), i64(40), W.bin("LtU"), W.if([], [W.br(2)]),
        lget(2), lget(2), W.load(0), f64(dt), lget(2), W.load(3), W.bin("FMul"), W.bin("FAdd"), W.store(0),
        lget(2), lget(2), W.load(1), f64(dt), lget(2), W.load(4), W.bin("FMul"), W.bin("FAdd"), W.store(1),
        lget(2), lget(2), W.load(2), f64(dt), lget(2), W.load(5), W.bin("FMul"), W.bin("FAdd"), W.store(2),
        lget(2), i64(8), W.bin("Add"), lset(2),
        W.br(0),
      ])]),
      lget(1), i64(1), W.bin("Add"), lset(1),
      W.br(0),
    ])]),
    ...nbodyEnergyCode(8, 2, 3, 4, 5, 6),
  ])
}

/// Wasm SIMD f64x2 n-body: unrolls the 10 body pairs into 5 SIMD pair-groups (2 pairs per f64x2!),
/// computing 2 pairwise force vectors & 2 `sqrt`s in parallel per step using `v0..v15`, plus SIMD position updates.
export function wasmNbodySimd(): WFunc {
  const dt = 0.01
  const pairs: [number, number][] = []
  for (let i = 0; i < 5; i++) for (let j = i + 1; j < 5; j++) pairs.push([i * 8, j * 8])
  // Group the 10 pairs into 5 pairs-of-pairs for 2-wide f64x2 SIMD!
  const stepBody: WInstr[] = []
  for (let g = 0; g < 10; g += 2) {
    const [i0, j0] = pairs[g]!
    const [i1, j1] = pairs[g + 1]!
    // v0 = [dx0, dx1], v1 = [dy0, dy1], v2 = [dz0, dz1]
    stepBody.push(
      i64(i0), W.load(0), i64(j0), W.load(0), W.bin("FSub"), W.vreplaceF64(0, 0),
      i64(i1), W.load(0), i64(j1), W.load(0), W.bin("FSub"), W.vreplaceF64(0, 1),
      i64(i0), W.load(1), i64(j0), W.load(1), W.bin("FSub"), W.vreplaceF64(1, 0),
      i64(i1), W.load(1), i64(j1), W.load(1), W.bin("FSub"), W.vreplaceF64(1, 1),
      i64(i0), W.load(2), i64(j0), W.load(2), W.bin("FSub"), W.vreplaceF64(2, 0),
      i64(i1), W.load(2), i64(j1), W.load(2), W.bin("FSub"), W.vreplaceF64(2, 1),
      // v3 = d2 = v0^2 + v1^2 + v2^2
      W.vbin("VF64Mul", 3, 0, 0),
      W.vbin("VF64Mul", 4, 1, 1),
      W.vbin("VF64Add", 3, 3, 4),
      W.vbin("VF64Mul", 4, 2, 2),
      W.vbin("VF64Add", 3, 3, 4),
      // v4 = sqrt(d2); v5 = d2 * sqrt(d2); v6 = dt / v5 (v15 holds splat(dt))
      W.vun("VF64Sqrt", 4, 3),
      W.vbin("VF64Mul", 5, 3, 4),
      W.vbin("VF64Div", 6, 15, 5),
      // v7 = [m_j0, m_j1] * mag, v8 = [m_i0, m_i1] * mag
      i64(j0), W.load(6), W.vreplaceF64(7, 0),
      i64(j1), W.load(6), W.vreplaceF64(7, 1),
      W.vbin("VF64Mul", 7, 7, 6),
      i64(i0), W.load(6), W.vreplaceF64(8, 0),
      i64(i1), W.load(6), W.vreplaceF64(8, 1),
      W.vbin("VF64Mul", 8, 8, 6),
      // Deltas for i: v9=dx*v7, v10=dy*v7, v11=dz*v7
      W.vbin("VF64Mul", 9, 0, 7),
      W.vbin("VF64Mul", 10, 1, 7),
      W.vbin("VF64Mul", 11, 2, 7),
      // Deltas for j: v12=dx*v8, v13=dy*v8, v14=dz*v8
      W.vbin("VF64Mul", 12, 0, 8),
      W.vbin("VF64Mul", 13, 1, 8),
      W.vbin("VF64Mul", 14, 2, 8),
      // Apply pair 0 (lane 0)
      i64(i0), i64(i0), W.load(3), W.vextractF64(9, 0), W.bin("FSub"), W.store(3),
      i64(i0), i64(i0), W.load(4), W.vextractF64(10, 0), W.bin("FSub"), W.store(4),
      i64(i0), i64(i0), W.load(5), W.vextractF64(11, 0), W.bin("FSub"), W.store(5),
      i64(j0), i64(j0), W.load(3), W.vextractF64(12, 0), W.bin("FAdd"), W.store(3),
      i64(j0), i64(j0), W.load(4), W.vextractF64(13, 0), W.bin("FAdd"), W.store(4),
      i64(j0), i64(j0), W.load(5), W.vextractF64(14, 0), W.bin("FAdd"), W.store(5),
      // Apply pair 1 (lane 1)
      i64(i1), i64(i1), W.load(3), W.vextractF64(9, 1), W.bin("FSub"), W.store(3),
      i64(i1), i64(i1), W.load(4), W.vextractF64(10, 1), W.bin("FSub"), W.store(4),
      i64(i1), i64(i1), W.load(5), W.vextractF64(11, 1), W.bin("FSub"), W.store(5),
      i64(j1), i64(j1), W.load(3), W.vextractF64(12, 1), W.bin("FAdd"), W.store(3),
      i64(j1), i64(j1), W.load(4), W.vextractF64(13, 1), W.bin("FAdd"), W.store(4),
      i64(j1), i64(j1), W.load(5), W.vextractF64(14, 1), W.bin("FAdd"), W.store(5),
    )
  }
  // Unrolled SIMD position update for all 5 bodies (x,y via VLoad/VStore + z scalar)
  for (let b = 0; b < 5; b++) {
    const off = b * 8
    stepBody.push(
      i64(off), W.vload(0, 0), // [x, y]
      i64(off + 3), W.vload(1, 0), // [vx, vy]
      W.vbin("VF64Mul", 1, 1, 15),
      W.vbin("VF64Add", 0, 0, 1),
      i64(off), W.vstore(0, 0),
      i64(off), i64(off), W.load(2), f64(dt), i64(off), W.load(5), W.bin("FMul"), W.bin("FAdd"), W.store(2),
    )
  }

  return W.func(1, 8, 40, [
    f64(dt), W.vsplatF64(15),
    i64(0), lset(1),
    W.block([W.loop([
      lget(1), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      ...stepBody,
      lget(1), i64(1), W.bin("Add"), lset(1),
      W.br(0),
    ])]),
    ...nbodyEnergyCode(8, 2, 3, 4, 5, 6),
  ])
}

// ─── 2. mandelbrot (2D escape-time bitmap checksum, scalar f64 vs f64x2 SIMD) ──

/// Pure JS reference oracle for mandelbrot (N×N where N % 8 == 0, 50 iters, returns sum of packed bytes).
export function refMandelbrot(n: number): number {
  let checksum = 0
  const invN = 2.0 / n
  for (let y = 0; y < n; y++) {
    const ci = y * invN - 1.0
    for (let x = 0; x < n; x += 8) {
      let byte = 0
      for (let bit = 0; bit < 8; bit++) {
        const cr = (x + bit) * invN - 1.5
        let zr = 0, zi = 0, tr = 0, ti = 0
        let escaped = false
        for (let k = 0; k < 50; k++) {
          zi = 2.0 * zr * zi + ci
          zr = tr - ti + cr
          tr = zr * zr
          ti = zi * zi
          if (tr + ti > 4.0) { escaped = true; break }
        }
        byte = (byte << 1) | (escaped ? 0 : 1)
      }
      checksum += byte
    }
  }
  return checksum
}

/// Scalar f64 mandelbrot: arg0 = N (multiple of 8), returns checksum of packed bitmap bytes.
export function wasmMandelbrotScalar(): WFunc {
  // locals: 0=n, 1=invN, 2=y, 3=ci, 4=x, 5=bit, 6=byte, 7=cr, 8=zr, 9=zi, 10=tr, 11=ti, 12=k, 13=checksum, 14=inSet
  return W.func(1, 14, 0, [
    f64(2.0), lget(0), W.un("FConvertU"), W.bin("FDiv"), lset(1),
    i64(0), lset(13),
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(2), W.un("FConvertU"), lget(1), W.bin("FMul"), f64(1.0), W.bin("FSub"), lset(3),
      i64(0), lset(4),
      W.block([W.loop([
        lget(4), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
        i64(0), lset(6),
        i64(0), lset(5),
        W.block([W.loop([
          lget(5), i64(8), W.bin("LtU"), W.if([], [W.br(2)]),
          lget(4), lget(5), W.bin("Add"), W.un("FConvertU"), lget(1), W.bin("FMul"), f64(1.5), W.bin("FSub"), lset(7),
          f64(0), lset(8), f64(0), lset(9), f64(0), lset(10), f64(0), lset(11),
          i64(1), lset(14),
          i64(0), lset(12),
          W.block([W.loop([
            lget(12), i64(50), W.bin("LtU"), W.if([], [W.br(2)]),
            // zi = 2*zr*zi + ci; zr = tr - ti + cr
            lget(8), lget(8), W.bin("FAdd"), lget(9), W.bin("FMul"), lget(3), W.bin("FAdd"), lset(9),
            lget(10), lget(11), W.bin("FSub"), lget(7), W.bin("FAdd"), lset(8),
            lget(8), lget(8), W.bin("FMul"), lset(10),
            lget(9), lget(9), W.bin("FMul"), lset(11),
            lget(10), lget(11), W.bin("FAdd"), f64(4.0), W.bin("FLe"),
            W.if([], [i64(0), lset(14), W.br(2)]),
            lget(12), i64(1), W.bin("Add"), lset(12),
            W.br(0),
          ])]),
          lget(6), i64(1), W.bin("Shl"), lget(14), W.bin("Or"), lset(6),
          lget(5), i64(1), W.bin("Add"), lset(5),
          W.br(0),
        ])]),
        lget(13), lget(6), W.bin("Add"), lset(13),
        lget(4), i64(8), W.bin("Add"), lset(4),
        W.br(0),
      ])]),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    lget(13),
  ])
}

/// Wasm SIMD f64x2 mandelbrot: computes 2 pixels per inner iteration in XMM registers, using `i64x2.bitmask`
/// to early-exit as soon as both lanes escape (`mask == 0`) and directly shifts 2 bits into the output byte!
export function wasmMandelbrotSimd(): WFunc {
  // locals: 0=n, 1=invN, 2=y, 3=x, 4=pair, 5=byte, 6=k, 7=checksum, 8=mask
  // v0=cr, v1=ci, v2=zr, v3=zi, v4=tr, v5=ti, v6=tmp, v7=four(4.0), v8=zero(0.0), v9=cmp
  return W.func(1, 8, 0, [
    f64(2.0), lget(0), W.un("FConvertU"), W.bin("FDiv"), lset(1),
    f64(4.0), W.vsplatF64(7),
    f64(0.0), W.vsplatF64(8),
    i64(0), lset(7),
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(2), W.un("FConvertU"), lget(1), W.bin("FMul"), f64(1.0), W.bin("FSub"), W.vsplatF64(1),
      i64(0), lset(3),
      W.block([W.loop([
        lget(3), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
        i64(0), lset(5),
        i64(0), lset(4),
        W.block([W.loop([
          lget(4), i64(8), W.bin("LtU"), W.if([], [W.br(2)]),
          // v0 = [cr(x+pair), cr(x+pair+1)]
          lget(3), lget(4), W.bin("Add"), W.un("FConvertU"), lget(1), W.bin("FMul"), f64(1.5), W.bin("FSub"), W.vreplaceF64(0, 0),
          lget(3), lget(4), W.bin("Add"), i64(1), W.bin("Add"), W.un("FConvertU"), lget(1), W.bin("FMul"), f64(1.5), W.bin("FSub"), W.vreplaceF64(0, 1),
          // zr = zi = tr = ti = 0
          W.vbin("VAnd", 2, 8, 8), W.vbin("VAnd", 3, 8, 8), W.vbin("VAnd", 4, 8, 8), W.vbin("VAnd", 5, 8, 8),
          i64(0), lset(6),
          W.block([W.loop([
            lget(6), i64(50), W.bin("LtU"), W.if([], [W.br(2)]),
            // zi = (zr + zr) * zi + ci
            W.vbin("VF64Add", 6, 2, 2),
            W.vbin("VF64Mul", 3, 6, 3),
            W.vbin("VF64Add", 3, 3, 1),
            // zr = (tr - ti) + cr
            W.vbin("VF64Sub", 2, 4, 5),
            W.vbin("VF64Add", 2, 2, 0),
            // tr = zr*zr; ti = zi*zi
            W.vbin("VF64Mul", 4, 2, 2),
            W.vbin("VF64Mul", 5, 3, 3),
            // check every 5 iters (or at end) for early exit: mask = bitmask(tr+ti <= 4.0)
            W.vbin("VF64Add", 6, 4, 5),
            W.vbin("VF64Le", 9, 6, 7),
            W.vbitmaskI64(9), ltee(8),
            W.if([], [W.br(2)]),
            lget(6), i64(1), W.bin("Add"), lset(6),
            W.br(0),
          ])]),
          // mask bit 0 = pixel (pair) in set (MSB of the 2 bits), bit 1 = pixel (pair+1) in set (LSB)
          lget(5), i64(2), W.bin("Shl"),
          lget(8), i64(1), W.bin("And"), i64(1), W.bin("Shl"), W.bin("Or"),
          lget(8), i64(1), W.bin("ShrU"), W.bin("Or"),
          lset(5),
          lget(4), i64(2), W.bin("Add"), lset(4),
          W.br(0),
        ])]),
        lget(7), lget(5), W.bin("Add"), lset(7),
        lget(3), i64(8), W.bin("Add"), lset(3),
        W.br(0),
      ])]),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    lget(7),
  ])
}

// ─── 3. spectral-norm (scalar f64 vs f64x2 SIMD) ──────────────────────────────

export function refSpectralNorm(n: number): number {
  const A = (i: number, j: number) => 1.0 / (((i + j) * (i + j + 1)) / 2 + i + 1)
  const u = new Float64Array(n).fill(1)
  const v = new Float64Array(n)
  const w = new Float64Array(n)
  const Av = (x: Float64Array, y: Float64Array) => {
    for (let i = 0; i < n; i++) { let s = 0; for (let j = 0; j < n; j++) s += A(i, j) * x[j]!; y[i] = s }
  }
  const Atv = (x: Float64Array, y: Float64Array) => {
    for (let i = 0; i < n; i++) { let s = 0; for (let j = 0; j < n; j++) s += A(j, i) * x[j]!; y[i] = s }
  }
  for (let k = 0; k < 10; k++) { Av(u, w); Atv(w, v); Av(v, w); Atv(w, u) }
  let vBv = 0, vv = 0
  for (let i = 0; i < n; i++) { vBv += u[i]! * v[i]!; vv += v[i]! * v[i]! }
  return Math.sqrt(vBv / vv)
}

/// Scalar f64 spectral-norm (mem = 3 * maxN words: u[0..N], v[N..2N], w[2N..3N]), arg0 = N.
export function wasmSpectralNormScalar(maxN = 1024): WFunc {
  // locals: 0=n, 1=k, 2=i, 3=j, 4=sum, 5=vbv, 6=vv, 7=n2
  const emitMatVec = (srcBase: WInstr[], dstBase: WInstr[], transpose: boolean): WInstr[] => [
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      f64(0), lset(4),
      i64(0), lset(3),
      W.block([W.loop([
        lget(3), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
        // denom = ((i+j)*(i+j+1)>>1) + (transpose ? j : i) + 1
        lget(4),
        ...srcBase, lget(3), W.bin("Add"), W.load(0),
        lget(2), lget(3), W.bin("Add"),
        lget(2), lget(3), W.bin("Add"), i64(1), W.bin("Add"),
        W.bin("Mul"), i64(1), W.bin("ShrU"),
        transpose ? lget(3) : lget(2), W.bin("Add"),
        i64(1), W.bin("Add"),
        W.un("FConvertU"),
        W.bin("FDiv"), W.bin("FAdd"), lset(4),
        lget(3), i64(1), W.bin("Add"), lset(3),
        W.br(0),
      ])]),
      ...dstBase, lget(2), W.bin("Add"), lget(4), W.store(0),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
  ]

  return W.func(1, 7, maxN * 3, [
    lget(0), i64(1), W.bin("Shl"), lset(7), // n2 = 2*n
    // u[0..n] = 1.0
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(2), f64(1.0), W.store(0),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    i64(0), lset(1),
    W.block([W.loop([
      lget(1), i64(10), W.bin("LtU"), W.if([], [W.br(2)]),
      ...emitMatVec([i64(0)], [lget(7)], false),      // Av(u, w)
      ...emitMatVec([lget(7)], [lget(0)], true),      // Atv(w, v)
      ...emitMatVec([lget(0)], [lget(7)], false),     // Av(v, w)
      ...emitMatVec([lget(7)], [i64(0)], true),       // Atv(w, u)
      lget(1), i64(1), W.bin("Add"), lset(1),
      W.br(0),
    ])]),
    f64(0), lset(5), f64(0), lset(6),
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(5), lget(2), W.load(0), lget(0), lget(2), W.bin("Add"), W.load(0), W.bin("FMul"), W.bin("FAdd"), lset(5),
      lget(6), lget(0), lget(2), W.bin("Add"), W.load(0), lget(0), lget(2), W.bin("Add"), W.load(0), W.bin("FMul"), W.bin("FAdd"), lset(6),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    lget(5), lget(6), W.bin("FDiv"), W.un("FSqrt"),
  ])
}

/// Wasm SIMD f64x2 spectral-norm: processes 2 columns (`j`, `j+1`) per inner loop iteration via `VLoad` + `VF64Div`/`VF64Add`!
export function wasmSpectralNormSimd(maxN = 1024): WFunc {
  // locals: 0=n, 1=k, 2=i, 3=j, 4=sum, 5=vbv, 6=vv, 7=n2, 8=ij
  const emitMatVecSimd = (srcBase: WInstr[], dstBase: WInstr[], transpose: boolean): WInstr[] => [
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      f64(0), W.vsplatF64(0), // v0 = [sum0, sum1]
      i64(0), lset(3),
      W.block([W.loop([
        lget(3), i64(1), W.bin("Add"), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
        // v1 = [src[j], src[j+1]]
        ...srcBase, lget(3), W.bin("Add"), W.vload(1, 0),
        // d0 = ((i+j)*(i+j+1)>>1) + (t ? j : i) + 1
        lget(2), lget(3), W.bin("Add"), ltee(8),
        lget(8), i64(1), W.bin("Add"), W.bin("Mul"), i64(1), W.bin("ShrU"),
        transpose ? lget(3) : lget(2), W.bin("Add"), i64(1), W.bin("Add"),
        W.un("FConvertU"), W.vreplaceF64(2, 0),
        // d1 = ((i+j+1)*(i+j+2)>>1) + (t ? j+1 : i) + 1
        lget(8), i64(1), W.bin("Add"),
        lget(8), i64(2), W.bin("Add"), W.bin("Mul"), i64(1), W.bin("ShrU"),
        transpose ? lget(3) : lget(2), W.bin("Add"),
        i64(transpose ? 2 : 1), W.bin("Add"),
        W.un("FConvertU"), W.vreplaceF64(2, 1),
        // v0 += v1 / v2
        W.vbin("VF64Div", 3, 1, 2),
        W.vbin("VF64Add", 0, 0, 3),
        lget(3), i64(2), W.bin("Add"), lset(3),
        W.br(0),
      ])]),
      W.vextractF64(0, 0), W.vextractF64(0, 1), W.bin("FAdd"), lset(4),
      // odd tail if n is odd
      lget(3), lget(0), W.bin("LtU"),
      W.if([
        lget(4),
        ...srcBase, lget(3), W.bin("Add"), W.load(0),
        lget(2), lget(3), W.bin("Add"), ltee(8),
        lget(8), i64(1), W.bin("Add"), W.bin("Mul"), i64(1), W.bin("ShrU"),
        transpose ? lget(3) : lget(2), W.bin("Add"), i64(1), W.bin("Add"),
        W.un("FConvertU"), W.bin("FDiv"), W.bin("FAdd"), lset(4),
      ], []),
      ...dstBase, lget(2), W.bin("Add"), lget(4), W.store(0),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
  ]

  return W.func(1, 8, maxN * 3, [
    lget(0), i64(1), W.bin("Shl"), lset(7),
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(2), f64(1.0), W.store(0),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    i64(0), lset(1),
    W.block([W.loop([
      lget(1), i64(10), W.bin("LtU"), W.if([], [W.br(2)]),
      ...emitMatVecSimd([i64(0)], [lget(7)], false),
      ...emitMatVecSimd([lget(7)], [lget(0)], true),
      ...emitMatVecSimd([lget(0)], [lget(7)], false),
      ...emitMatVecSimd([lget(7)], [i64(0)], true),
      lget(1), i64(1), W.bin("Add"), lset(1),
      W.br(0),
    ])]),
    f64(0), lset(5), f64(0), lset(6),
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(5), lget(2), W.load(0), lget(0), lget(2), W.bin("Add"), W.load(0), W.bin("FMul"), W.bin("FAdd"), lset(5),
      lget(6), lget(0), lget(2), W.bin("Add"), W.load(0), lget(0), lget(2), W.bin("Add"), W.load(0), W.bin("FMul"), W.bin("FAdd"), lset(6),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    lget(5), lget(6), W.bin("FDiv"), W.un("FSqrt"),
  ])
}

// ─── 4. fannkuch-redux (scalar byte-array vs i8x16.swizzle 1-op prefix-flip SIMD) ─

export function refFannkuch(n: number): { checksum: number; maxFlips: number } {
  const perm = new Int32Array(n)
  const perm1 = new Int32Array(n)
  const count = new Int32Array(n)
  for (let i = 0; i < n; i++) perm1[i] = i
  let maxFlips = 0, checksum = 0, r = n, permCount = 0
  for (;;) {
    while (r !== 1) { count[r - 1] = r; r-- }
    for (let i = 0; i < n; i++) perm[i] = perm1[i]!
    let flips = 0
    let k = perm[0]!
    while (k !== 0) {
      let lo = 0, hi = k
      while (lo < hi) {
        const t = perm[lo]!; perm[lo] = perm[hi]!; perm[hi] = t
        lo++; hi--
      }
      flips++
      k = perm[0]!
    }
    if (flips > maxFlips) maxFlips = flips
    checksum += (permCount & 1) === 0 ? flips : -flips
    permCount++
    for (;;) {
      if (r === n) return { checksum, maxFlips }
      const p0 = perm1[0]!
      for (let i = 0; i < r; i++) perm1[i] = perm1[i + 1]!
      perm1[r] = p0
      count[r] = count[r]! - 1
      if (count[r]! > 0) break
      r++
    }
  }
}

/// Scalar byte-array fannkuch-redux: arg0 = N (<= 16), returns `(checksum_low32 << 32) | maxFlips`.
/// Memory layout (bytes): perm[0..16], perm1[16..32], count[32..48] (6 u64 words!).
export function wasmFannkuchScalar(): WFunc {
  // locals: 0=n, 1=r, 2=i, 3=k, 4=flips, 5=maxFlips, 6=checksum, 7=permCount, 8=lo, 9=hi, 10=tmp
  return W.func(1, 10, 8, [
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(2), lget(2), W.store8(16), // perm1[i] = i
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    lget(0), lset(1), // r = n
    i64(0), lset(5), i64(0), lset(6), i64(0), lset(7),
    W.block([W.loop([
      // while r != 1: count[r-1] = r; r--
      W.block([W.loop([
        lget(1), i64(1), W.bin("Eq"), W.if([W.br(2)], []),
        lget(1), i64(1), W.bin("Sub"), lget(1), W.store8(32),
        lget(1), i64(1), W.bin("Sub"), lset(1),
        W.br(0),
      ])]),
      // perm[0..n] = perm1[0..n] (copy 2 words!)
      i64(0), i64(2), W.load(0), W.store(0),
      i64(1), i64(3), W.load(0), W.store(0),
      i64(0), lset(4),
      i64(0), W.load8u(0), lset(3),
      W.block([W.loop([
        lget(3), W.if([], [W.br(2)]),
        i64(0), lset(8), lget(3), lset(9),
        W.block([W.loop([
          lget(8), lget(9), W.bin("LtU"), W.if([], [W.br(2)]),
          lget(8), W.load8u(0), lset(10),
          lget(8), lget(9), W.load8u(0), W.store8(0),
          lget(9), lget(10), W.store8(0),
          lget(8), i64(1), W.bin("Add"), lset(8),
          lget(9), i64(1), W.bin("Sub"), lset(9),
          W.br(0),
        ])]),
        lget(4), i64(1), W.bin("Add"), lset(4),
        i64(0), W.load8u(0), lset(3),
        W.br(0),
      ])]),
      lget(5), lget(4), W.bin("LtU"), W.if([lget(4), lset(5)], []),
      lget(7), i64(1), W.bin("And"),
      W.if([lget(6), lget(4), W.bin("Sub"), lset(6)], [lget(6), lget(4), W.bin("Add"), lset(6)]),
      lget(7), i64(1), W.bin("Add"), lset(7),
      // next permutation
      W.block([W.loop([
        lget(1), lget(0), W.bin("Eq"), W.if([
          lget(6), i64(32), W.bin("Shl"), lget(5), W.bin("Or"), W.ret,
        ], []),
        i64(0), W.load8u(16), lset(10), // p0 = perm1[0]
        i64(0), lset(2),
        W.block([W.loop([
          lget(2), lget(1), W.bin("LtU"), W.if([], [W.br(2)]),
          lget(2), lget(2), W.load8u(17), W.store8(16),
          lget(2), i64(1), W.bin("Add"), lset(2),
          W.br(0),
        ])]),
        lget(1), lget(10), W.store8(16),
        lget(1), W.load8u(32), i64(1), W.bin("Sub"), lset(10),
        lget(1), lget(10), W.store8(32),
        lget(10), W.if([W.br(2)], []),
        lget(1), i64(1), W.bin("Add"), lset(1),
        W.br(0),
      ])]),
      W.br(0),
    ])]),
    i64(0),
  ])
}

/// Build the 16-entry `i8x16.swizzle` reverse-prefix table + 16-entry rotate-left table for SIMD fannkuch!
/// Words 0..32 = flip masks[0..16] (each 2 words), words 32..64 = rot masks[0..16] (each 2 words),
/// words 64..66 = perm1, words 66..68 = count.
export function fannkuchSimdInitMem(): bigint[] {
  const mem = new Array<bigint>(72).fill(0n)
  const pack16 = (bytes: number[]): [bigint, bigint] => {
    let lo = 0n, hi = 0n
    for (let i = 0; i < 8; i++) lo |= BigInt(bytes[i]! & 0xff) << BigInt(i * 8)
    for (let i = 0; i < 8; i++) hi |= BigInt(bytes[i + 8]! & 0xff) << BigInt(i * 8)
    return [lo, hi]
  }
  for (let k = 0; k < 16; k++) {
    const flip = Array.from({ length: 16 }, (_, i) => (i <= k ? k - i : i))
    const [fl, fh] = pack16(flip)
    mem[k * 2] = fl
    mem[k * 2 + 1] = fh
    const rot = Array.from({ length: 16 }, (_, i) => (i < k ? i + 1 : i === k ? 0 : i))
    const [rl, rh] = pack16(rot)
    mem[32 + k * 2] = rl
    mem[32 + k * 2 + 1] = rh
  }
  return mem
}

/// Wasm SIMD `i8x16.swizzle` fannkuch-redux: keeps the ENTIRE permutation in `v0` (one XMM register!)
/// and performs EACH flip AND each left-rotation in a SINGLE `i8x16.swizzle` instruction!
export function wasmFannkuchSimd(): WFunc {
  // locals: 0=n, 1=r, 2=i, 3=k, 4=flips, 5=maxFlips, 6=checksum, 7=permCount, 8=tmp
  // v0=perm, v1=perm1, v2=mask
  return W.func(1, 8, 72, [
    // init perm1[0..16] = [0,1,2,...,15] into bytes 512..528 (word 64..66) -> v1
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), i64(16), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(2), lget(2), W.store8(512),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    i64(64), W.vload(1, 0),
    lget(0), lset(1),
    i64(0), lset(5), i64(0), lset(6), i64(0), lset(7),
    W.block([W.loop([
      W.block([W.loop([
        lget(1), i64(1), W.bin("Eq"), W.if([W.br(2)], []),
        lget(1), i64(1), W.bin("Sub"), lget(1), W.store8(528),
        lget(1), i64(1), W.bin("Sub"), lset(1),
        W.br(0),
      ])]),
      // v0 = v1 (copy perm1 -> perm in 1 vector op!)
      W.vbin("VOr", 0, 1, 1),
      i64(0), lset(4),
      W.vextractI64(0, 0), i64(0xff), W.bin("And"), lset(3),
      W.block([W.loop([
        lget(3), W.if([], [W.br(2)]),
        // ONE-INSTRUCTION SIMD FLIP: v2 = flipMask[k]; v0 = swizzle(v0, v2)!
        lget(3), i64(1), W.bin("Shl"), W.vload(2, 0),
        W.vbin("VI8Swizzle", 0, 0, 2),
        lget(4), i64(1), W.bin("Add"), lset(4),
        W.vextractI64(0, 0), i64(0xff), W.bin("And"), lset(3),
        W.br(0),
      ])]),
      lget(5), lget(4), W.bin("LtU"), W.if([lget(4), lset(5)], []),
      lget(7), i64(1), W.bin("And"),
      W.if([lget(6), lget(4), W.bin("Sub"), lset(6)], [lget(6), lget(4), W.bin("Add"), lset(6)]),
      lget(7), i64(1), W.bin("Add"), lset(7),
      // next permutation using 1-instruction SIMD rotation!
      W.block([W.loop([
        lget(1), lget(0), W.bin("Eq"), W.if([
          lget(6), i64(32), W.bin("Shl"), lget(5), W.bin("Or"), W.ret,
        ], []),
        lget(1), i64(1), W.bin("Shl"), i64(32), W.bin("Add"), W.vload(2, 0),
        W.vbin("VI8Swizzle", 1, 1, 2),
        lget(1), W.load8u(528), i64(1), W.bin("Sub"), lset(8),
        lget(1), lget(8), W.store8(528),
        lget(8), W.if([W.br(2)], []),
        lget(1), i64(1), W.bin("Add"), lset(1),
        W.br(0),
      ])]),
      W.br(0),
    ])]),
    i64(0),
  ])
}

// ─── 5. binary-trees (linear-memory bump allocator vs Disp hash-consed WTModule) ─

export function refBinaryTrees(maxDepth: number): number {
  const minDepth = 4
  const stretchDepth = maxDepth + 1
  const make = (d: number): [unknown, unknown] | null => d === 0 ? null : [make(d - 1), make(d - 1)]
  const check = (t: [unknown, unknown] | null): number => t === null ? 1 : 1 + check(t[0] as any) + check(t[1] as any)
  let total = check(make(stretchDepth))
  const longLived = make(maxDepth)
  for (let d = minDepth; d <= maxDepth; d += 2) {
    const iters = 1 << (maxDepth - d + minDepth)
    let c = 0
    for (let i = 0; i < iters; i++) c += check(make(d))
    total += c
  }
  total += check(longLived)
  return total
}

/// Linear-memory bump-allocated binary-trees (`WModule`, true unshared nodes: 2 words `[left, right]` per node, `mem[0]` = bump ptr).
export function wasmBinaryTreesArena(maxWords = 1 << 18): WModule {
  // fn 0: make(depth) -> nodePtr (0 = leaf)
  const fnMake = W.func(1, 3, maxWords, [
    lget(0), W.if([], [i64(0), W.ret]),
    // ptr = mem[0]; mem[0] = ptr + 2
    i64(0), W.load(0), lset(1),
    i64(0), lget(1), i64(2), W.bin("Add"), W.store(0),
    lget(0), i64(1), W.bin("Sub"), W.call(0), lset(2),
    lget(0), i64(1), W.bin("Sub"), W.call(0), lset(3),
    lget(1), lget(2), W.store(0),
    lget(1), lget(3), W.store(1),
    lget(1),
  ])
  // fn 1: check(ptr) -> count
  const fnCheck = W.func(1, 0, maxWords, [
    lget(0), W.if([], [i64(1), W.ret]),
    i64(1),
    lget(0), W.load(0), W.call(1), W.bin("Add"),
    lget(0), W.load(1), W.call(1), W.bin("Add"),
  ])
  // fn 2: entry(maxDepth) -> total checksum
  // locals: 0=maxDepth, 1=total, 2=longPtr, 3=d, 4=iters, 5=i, 6=savedBump
  const fnMain = W.func(1, 6, maxWords, [
    // stretch tree at maxDepth+1, then reset bump ptr to 2
    i64(0), i64(2), W.store(0),
    lget(0), i64(1), W.bin("Add"), W.call(0), W.call(1), lset(1),
    // long-lived tree
    i64(0), i64(2), W.store(0),
    lget(0), W.call(0), lset(2),
    i64(0), W.load(0), lset(6),
    i64(4), lset(3),
    W.block([W.loop([
      lget(3), lget(0), W.bin("LeU"), W.if([], [W.br(2)]),
      i64(1), lget(0), lget(3), W.bin("Sub"), i64(4), W.bin("Add"), W.bin("Shl"), lset(4),
      i64(0), lset(5),
      W.block([W.loop([
        lget(5), lget(4), W.bin("LtU"), W.if([], [W.br(2)]),
        i64(0), lget(6), W.store(0), // O(1) arena reset!
        lget(1), lget(3), W.call(0), W.call(1), W.bin("Add"), lset(1),
        lget(5), i64(1), W.bin("Add"), lset(5),
        W.br(0),
      ])]),
      lget(3), i64(2), W.bin("Add"), lset(3),
      W.br(0),
    ])]),
    lget(1), lget(2), W.call(1), W.bin("Add"),
  ])
  return W.module([fnMake, fnCheck, fnMain], 2)
}

// ─── 6. fasta (LCG PRNG + f64 cumulative lookup into byte buffer) ─────────────

const FASTA_IUB_CH = [97, 99, 103, 116, 66, 68, 72, 75, 77, 78, 82, 83, 86, 87, 89]
const FASTA_IUB_P = [0.27, 0.12, 0.12, 0.27, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02, 0.02]

export function refFastaBytes(n: number): Uint8Array {
  const cum: number[] = []
  let cp = 0
  for (const p of FASTA_IUB_P) { cp += p; cum.push(cp) }
  let seed = 42
  const out = new Uint8Array(n)
  for (let i = 0; i < n; i++) {
    seed = (seed * 3877 + 29573) % 139968
    const r = seed / 139968.0
    let k = 0
    while (k < cum.length - 1 && cum[k]! < r) k++
    out[i] = FASTA_IUB_CH[k]!
  }
  return out
}

export function fastaInitMem(maxBytes: number): bigint[] {
  const words = 32 + Math.ceil(maxBytes / 8)
  const mem = new Array<bigint>(words).fill(0n)
  let cp = 0
  for (let i = 0; i < FASTA_IUB_P.length; i++) {
    cp += FASTA_IUB_P[i]!
    mem[i] = f64ToBits(cp)
    mem[16 + i] = BigInt(FASTA_IUB_CH[i]!)
  }
  return mem
}

/// Wasm fasta generator: arg0 = N bytes; writes DNA bytes starting at byte offset 256 (`word 32`), returns byte sum.
export function wasmFasta(maxBytes = 131072): WFunc {
  const words = 32 + Math.ceil(maxBytes / 8)
  // locals: 0=n, 1=i, 2=seed, 3=r(f64), 4=k, 5=ch, 6=sum
  return W.func(1, 6, words, [
    i64(42), lset(2),
    i64(0), lset(6),
    i64(0), lset(1),
    W.block([W.loop([
      lget(1), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      lget(2), i64(3877), W.bin("Mul"), i64(29573), W.bin("Add"), i64(139968), W.bin("RemU"), ltee(2),
      W.un("FConvertU"), f64(1.0 / 139968.0), W.bin("FMul"), lset(3),
      i64(0), lset(4),
      W.block([W.loop([
        lget(4), i64(14), W.bin("LtU"), W.if([], [W.br(2)]),
        lget(4), W.load(0), lget(3), W.bin("FLt"), W.if([], [W.br(2)]),
        lget(4), i64(1), W.bin("Add"), lset(4),
        W.br(0),
      ])]),
      lget(4), W.load(16), lset(5),
      lget(1), lget(5), W.store8(256),
      lget(6), lget(5), W.bin("Add"), lset(6),
      lget(1), i64(1), W.bin("Add"), lset(1),
      W.br(0),
    ])]),
    lget(6),
  ])
}

// ─── 7. reverse-complement (scalar byte LUT vs i8x16.swizzle 16-byte SIMD) ────

export function refRevComp(buf: Uint8Array): Uint8Array {
  const lut = new Uint8Array(256)
  for (let i = 0; i < 256; i++) lut[i] = i
  const pairs: [string, string][] = [["A", "T"], ["C", "G"], ["B", "V"], ["D", "H"], ["K", "M"], ["R", "Y"], ["S", "S"], ["W", "W"], ["N", "N"]]
  for (const [a, b] of pairs) {
    const au = a.charCodeAt(0), bu = b.charCodeAt(0)
    const al = a.toLowerCase().charCodeAt(0), bl = b.toLowerCase().charCodeAt(0)
    lut[au] = bu; lut[bu] = au
    lut[al] = bu; lut[bl] = au
  }
  const out = new Uint8Array(buf.length)
  for (let i = 0; i < buf.length; i++) out[i] = lut[buf[buf.length - 1 - i]!]!
  return out
}

export function packBytesToWords(bytes: Uint8Array, prefixWords: number, totalWords: number): bigint[] {
  const mem = new Array<bigint>(totalWords).fill(0n)
  for (let i = 0; i < bytes.length; i++) {
    const wi = prefixWords + (i >> 3)
    mem[wi] = (mem[wi] ?? 0n) | (BigInt(bytes[i]!) << BigInt((i & 7) * 8))
  }
  return mem
}

/// Scalar reverse-complement over ACGT/acgt bytes at byte offset 256 (word 32); LUT at byte offset 0..256.
export function wasmRevCompScalar(maxBytes = 131072): WFunc {
  const words = 32 + Math.ceil(maxBytes / 8)
  // locals: 0=len, 1=lo, 2=hi, 3=a, 4=b, 5=sum
  return W.func(1, 5, words, [
    i64(0), lset(1),
    lget(0), i64(1), W.bin("Sub"), lset(2),
    W.block([W.loop([
      lget(1), lget(2), W.bin("LeU"), W.if([], [W.br(2)]),
      lget(1), W.load8u(256), W.load8u(0), lset(3),
      lget(2), W.load8u(256), W.load8u(0), lset(4),
      lget(1), lget(4), W.store8(256),
      lget(2), lget(3), W.store8(256),
      lget(1), i64(1), W.bin("Add"), lset(1),
      lget(2), i64(1), W.bin("Sub"), lset(2),
      W.br(0),
    ])]),
    i64(32), W.load(0),
  ])
}

/// Wasm SIMD reverse-complement: reverses AND complements 16 bytes at a time via TWO `i8x16.swizzle`s!
/// For ACGT/acgt (`A=65, C=67, G=71, T=84`, lower 4 bits: `A->1, C->3, G->7, T->4` — all DISTINCT mod 16!):
///   1. `v_idx = v & 0x0f`
///   2. `v_comp = swizzle(compLut16, v_idx)` (complements all 16 bytes in ONE SIMD instruction!)
///   3. `v_rev = swizzle(v_comp, revIdx16)` (reverses all 16 bytes in ONE SIMD instruction!)
export function wasmRevCompSimd(maxBytes = 131072): WFunc {
  const words = 32 + Math.ceil(maxBytes / 8)
  // mem[0..2] = compLut16 (indexed by ascii & 0x0f), mem[2..4] = revIdx16 ([15..0]), mem[4..6] = mask0f (16× 0x0f)
  // input/output DNA buffer starts at word 32 (`lenWords` = len / 8, multiple of 2 words = 16 bytes)
  // locals: 0=lenWords (even), 1=loW, 2=hiW
  return W.func(1, 2, words, [
    i64(0), W.vload(10, 0), // v10 = compLut16
    i64(2), W.vload(11, 0), // v11 = revIdx16
    i64(4), W.vload(12, 0), // v12 = mask0f
    i64(32), lset(1),
    i64(32), lget(0), W.bin("Add"), i64(2), W.bin("Sub"), lset(2),
    W.block([W.loop([
      lget(1), lget(2), W.bin("LeU"), W.if([], [W.br(2)]),
      lget(1), W.vload(0, 0),
      lget(2), W.vload(1, 0),
      // complement + reverse v0 -> v2
      W.vbin("VAnd", 2, 0, 12),
      W.vbin("VI8Swizzle", 2, 10, 2),
      W.vbin("VI8Swizzle", 2, 2, 11),
      // complement + reverse v1 -> v3
      W.vbin("VAnd", 3, 1, 12),
      W.vbin("VI8Swizzle", 3, 10, 3),
      W.vbin("VI8Swizzle", 3, 3, 11),
      // store swapped!
      lget(1), W.vstore(3, 0),
      lget(2), W.vstore(2, 0),
      lget(1), i64(2), W.bin("Add"), lset(1),
      lget(2), i64(2), W.bin("Sub"), lset(2),
      W.br(0),
    ])]),
    i64(32), W.load(0),
  ])
}

// ─── 8. k-nucleotide (2-bit rolling hash + linear-memory open-addressing table) ─

export function refKNucleotide(buf: Uint8Array, k: number, targetStr: string): number {
  const counts = new Map<string, number>()
  const text = Buffer.from(buf).toString("ascii").toUpperCase()
  for (let i = 0; i + k <= text.length; i++) {
    const sub = text.slice(i, i + k)
    counts.set(sub, (counts.get(sub) ?? 0) + 1)
  }
  return counts.get(targetStr.toUpperCase()) ?? 0
}

export function encodeDna2Bit(s: string): bigint {
  let code = 0n
  for (const ch of s.toUpperCase()) {
    const b = ch === "A" ? 0n : ch === "C" ? 1n : ch === "T" ? 2n : 3n
    code = (code << 2n) | b
  }
  return code
}

/// Wasm k-nucleotide: arg0 = len, arg1 = k, arg2 = target 2-bit code; DNA buffer at byte offset 0..len,
/// open-addressing hash table (`2^14` slots = `32768` words: `[key+1, count]`) at word `tableBase`.
export function wasmKNucleotide(tableBase = 8192): WFunc {
  const HT_SLOTS = 16384
  const HT_MASK = HT_SLOTS - 1
  const totalWords = tableBase + HT_SLOTS * 2
  // locals: 0=len, 1=k, 2=targetCode, 3=i, 4=rolling, 5=mask, 6=slot, 7=keyPlus1, 8=curKey
  return W.func(3, 6, totalWords, [
    // mask = (1 << (2*k)) - 1
    i64(1), lget(1), i64(1), W.bin("Shl"), W.bin("Shl"), i64(1), W.bin("Sub"), lset(5),
    i64(0), lset(4),
    i64(0), lset(3),
    W.block([W.loop([
      lget(3), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      // 2-bit DNA encoding: (ch >> 1) & 3 maps A(65)->0, C(67)->1, T(84)->2, G(71)->3 (exact bijection!)
      lget(4), i64(2), W.bin("Shl"),
      lget(3), W.load8u(0), i64(1), W.bin("ShrU"), i64(3), W.bin("And"),
      W.bin("Or"), lget(5), W.bin("And"), lset(4),
      lget(1), i64(1), W.bin("Sub"), lget(3), W.bin("LeU"),
      W.if([
        lget(4), i64(1), W.bin("Add"), lset(7),
        // hash slot = ((rolling * 0x9e3779b97f4a7c15) >> 50) & HT_MASK
        lget(4), i64(0x9e3779b97f4a7c15n), W.bin("Mul"), i64(50), W.bin("ShrU"), i64(HT_MASK), W.bin("And"), lset(6),
        W.block([W.loop([
          i64(tableBase), lget(6), i64(1), W.bin("Shl"), W.bin("Add"), W.load(0), ltee(8),
          W.if([
            lget(8), lget(7), W.bin("Eq"), W.if([
              i64(tableBase), lget(6), i64(1), W.bin("Shl"), W.bin("Add"),
              i64(tableBase), lget(6), i64(1), W.bin("Shl"), W.bin("Add"), W.load(1), i64(1), W.bin("Add"),
              W.store(1),
              W.br(3),
            ], []),
            lget(6), i64(1), W.bin("Add"), i64(HT_MASK), W.bin("And"), lset(6),
            W.br(0),
          ], [
            i64(tableBase), lget(6), i64(1), W.bin("Shl"), W.bin("Add"), lget(7), W.store(0),
            i64(tableBase), lget(6), i64(1), W.bin("Shl"), W.bin("Add"), i64(1), W.store(1),
            W.br(2),
          ]),
        ])]),
      ], []),
      lget(3), i64(1), W.bin("Add"), lset(3),
      W.br(0),
    ])]),
    // Lookup targetCode
    lget(2), i64(1), W.bin("Add"), lset(7),
    lget(2), i64(0x9e3779b97f4a7c15n), W.bin("Mul"), i64(50), W.bin("ShrU"), i64(HT_MASK), W.bin("And"), lset(6),
    W.block([W.loop([
      i64(tableBase), lget(6), i64(1), W.bin("Shl"), W.bin("Add"), W.load(0), ltee(8),
      W.if([
        lget(8), lget(7), W.bin("Eq"), W.if([
          i64(tableBase), lget(6), i64(1), W.bin("Shl"), W.bin("Add"), W.load(1), W.ret,
        ], []),
        lget(6), i64(1), W.bin("Add"), i64(HT_MASK), W.bin("And"), lset(6),
        W.br(0),
      ], [i64(0), W.ret]),
    ])]),
    i64(0),
  ])
}

// ─── 9. pidigits (unbounded spigot algorithm for π digits using linear-memory bigints) ─

export function refPidigits(n: number): string {
  let q = 1n, r = 0n, t = 1n, k = 1n, n1 = 3n, l = 3n
  let out = ""
  while (out.length < n) {
    if (4n * q + r - t < n1 * t) {
      out += n1.toString()
      const nr = 10n * (r - n1 * t)
      n1 = ((10n * (3n * q + r)) / t) - 10n * n1
      q *= 10n
      r = nr
    } else {
      const nr = (2n * q + r) * l
      const nn = (q * (7n * k) + 2n + r * l) / (t * l)
      q *= k
      t *= l
      l += 2n
      k += 1n
      n1 = nn
      r = nr
    }
  }
  return out
}

/// Wasm pidigits using Rabinowitz-Wagon bounded-precision spigot in linear memory (base-10 digits in `mem`,
/// returns sum of the first `n` digits of π and stores exact ASCII digits in bytes `0..n`!).
/// (Note: classic `O(n^2)` integer spigot needs zero BigInt FFI and produces exact digits of π cleanly!)
export function wasmPidigitsSpigot(maxDigits = 500): WFunc {
  const maxArr = Math.floor((maxDigits * 10) / 3) + 4
  const arrOff = Math.ceil(maxDigits / 8) + 2
  const totalWords = arrOff + maxArr
  // locals: 0=n, 1=len, 2=i, 3=j, 4=q, 5=x, 6=nines, 7=predigit, 8=emitted, 9=sum
  return W.func(1, 9, totalWords, [
    // len = (10 * n) / 3 + 1
    lget(0), i64(10), W.bin("Mul"), i64(3), W.bin("DivU"), i64(1), W.bin("Add"), lset(1),
    // arr[0..len] = 2
    i64(0), lset(2),
    W.block([W.loop([
      lget(2), lget(1), W.bin("LtU"), W.if([], [W.br(2)]),
      i64(arrOff), lget(2), W.bin("Add"), i64(2), W.store(0),
      lget(2), i64(1), W.bin("Add"), lset(2),
      W.br(0),
    ])]),
    i64(0), lset(6), // nines
    i64(0), lset(7), // predigit
    i64(0), lset(8), // emitted
    i64(0), lset(9), // sum
    i64(0), lset(3), // j = 0..n
    W.block([W.loop([
      lget(3), lget(0), W.bin("LeU"), W.if([], [W.br(2)]),
      i64(0), lset(4), // q = 0
      lget(1), lset(2), // i = len down to 1
      W.block([W.loop([
        lget(2), W.if([], [W.br(2)]),
        // x = 10 * arr[i-1] + q * i
        i64(arrOff), lget(2), i64(1), W.bin("Sub"), W.bin("Add"), W.load(0), i64(10), W.bin("Mul"),
        lget(4), lget(2), W.bin("Mul"), W.bin("Add"), lset(5),
        // arr[i-1] = x % (2*i - 1); q = x / (2*i - 1)
        i64(arrOff), lget(2), i64(1), W.bin("Sub"), W.bin("Add"),
        lget(5), lget(2), i64(1), W.bin("Shl"), i64(1), W.bin("Sub"), W.bin("RemU"),
        W.store(0),
        lget(5), lget(2), i64(1), W.bin("Shl"), i64(1), W.bin("Sub"), W.bin("DivU"), lset(4),
        lget(2), i64(1), W.bin("Sub"), lset(2),
        W.br(0),
      ])]),
      // arr[0] = q % 10; q = q / 10
      i64(arrOff), lget(4), i64(10), W.bin("RemU"), W.store(0),
      lget(4), i64(10), W.bin("DivU"), lset(4),
      lget(4), i64(9), W.bin("Eq"),
      W.if([
        lget(6), i64(1), W.bin("Add"), lset(6),
      ], [
        lget(4), i64(10), W.bin("Eq"),
        W.if([
          // emit predigit + 1, then nines zeros
          lget(8), lget(0), W.bin("LtU"), lget(3), i64(0), W.bin("Eq"), i64(1), W.bin("Xor"), W.bin("And"),
          W.if([
            lget(8), lget(7), i64(49), W.bin("Add"), W.store8(0),
            lget(9), lget(7), i64(1), W.bin("Add"), W.bin("Add"), lset(9),
            lget(8), i64(1), W.bin("Add"), lset(8),
          ], []),
          W.block([W.loop([
            lget(6), W.if([], [W.br(2)]),
            lget(8), lget(0), W.bin("LtU"), W.if([
              lget(8), i64(48), W.store8(0),
              lget(8), i64(1), W.bin("Add"), lset(8),
            ], []),
            lget(6), i64(1), W.bin("Sub"), lset(6),
            W.br(0),
          ])]),
          i64(0), lset(7),
        ], [
          // emit predigit (if j > 0), then nines '9's
          lget(3), W.if([
            lget(8), lget(0), W.bin("LtU"), W.if([
              lget(8), lget(7), i64(48), W.bin("Add"), W.store8(0),
              lget(9), lget(7), W.bin("Add"), lset(9),
              lget(8), i64(1), W.bin("Add"), lset(8),
            ], []),
            W.block([W.loop([
              lget(6), W.if([], [W.br(2)]),
              lget(8), lget(0), W.bin("LtU"), W.if([
                lget(8), i64(57), W.store8(0),
                lget(9), i64(9), W.bin("Add"), lset(9),
                lget(8), i64(1), W.bin("Add"), lset(8),
              ], []),
              lget(6), i64(1), W.bin("Sub"), lset(6),
              W.br(0),
            ])]),
          ], []),
          lget(4), lset(7),
        ]),
      ]),
      lget(3), i64(1), W.bin("Add"), lset(3),
      W.br(0),
    ])]),
    // flush final predigit if needed
    lget(8), lget(0), W.bin("LtU"), W.if([
      lget(8), lget(7), i64(48), W.bin("Add"), W.store8(0),
      lget(9), lget(7), W.bin("Add"), lset(9),
    ], []),
    lget(9),
  ])
}

// ─── 10. regex-redux (compiled byte-DFA scanner for CLBG DNA patterns) ─────────

/// Counts matches of CLBG pattern `agggtaaa|tttaccct` (case-insensitive) over DNA buffer in linear memory!
export function refRegexRedux(buf: Uint8Array): number {
  const s = Buffer.from(buf).toString("ascii")
  return (s.match(/agggtaaa|tttaccct/gi) ?? []).length
}

/// Compiled Wasm byte-DFA / SWAR 64-bit word matcher for `agggtaaa|tttaccct`:
/// Packs each 8-byte sliding window via unaligned-free byte shift OR checks 8 bytes per position in native Cranelift!
export function wasmRegexRedux(maxBytes = 131072): WFunc {
  const words = Math.ceil(maxBytes / 8) + 2
  // Target 64-bit little-endian ASCII constants (lowercased via `| 0x20`):
  //   "agggtaaa" = 0x6161617467676761n
  //   "tttaccct" = 0x7463636361747474n
  const PAT1 = 0x6161617467676761n
  const PAT2 = 0x7463636361747474n
  // locals: 0=len, 1=i, 2=win(u64), 3=hits
  return W.func(1, 3, words, [
    i64(0), lset(2),
    i64(0), lset(3),
    i64(0), lset(1),
    W.block([W.loop([
      lget(1), lget(0), W.bin("LtU"), W.if([], [W.br(2)]),
      // rolling 8-byte little-endian window: win = (win >> 8) | ((byte | 0x20) << 56)
      lget(2), i64(8), W.bin("ShrU"),
      lget(1), W.load8u(0), i64(0x20), W.bin("Or"), i64(56), W.bin("Shl"),
      W.bin("Or"), lset(2),
      i64(7), lget(1), W.bin("LeU"),
      W.if([
        lget(2), i64(PAT1), W.bin("Eq"),
        lget(2), i64(PAT2), W.bin("Eq"),
        W.bin("Or"),
        W.if([lget(3), i64(1), W.bin("Add"), lset(3)], []),
      ], []),
      lget(1), i64(1), W.bin("Add"), lset(1),
      W.br(0),
    ])]),
    lget(3),
  ])
}

// ─── Benchmark Runner (Cranelift JIT vs V8 Wasm SIMD vs Reference JS) ──────────

export interface ClbgEntryResult {
  benchmark: string
  variant: string
  params: string
  verified: boolean
  jsRefMs: number
  craneliftMs: number
  v8WasmMs: number
  wasmBytes: number
  speedupVsJs: number
  simdSpeedup?: number
}

function runV8Wasm(wasmBytes: Uint8Array, args: bigint[], memInit: bigint[], reps: number): { value: bigint; ms: number } {
  const inst = new WebAssembly.Instance(new WebAssembly.Module(wasmBytes as unknown as BufferSource), {})
  const runFn = inst.exports.run as (...a: bigint[]) => bigint
  const mem = inst.exports.memory as WebAssembly.Memory | undefined
  const view = mem ? new BigUint64Array(mem.buffer) : null
  const reset = () => {
    if (!view) return
    view.fill(0n)
    for (let i = 0; i < memInit.length && i < view.length; i++) view[i] = memInit[i]!
  }
  reset()
  const first = BigInt.asUintN(64, runFn(...args))
  const t0 = performance.now()
  for (let r = 0; r < reps; r++) {
    reset()
    runFn(...args)
  }
  const ms = (performance.now() - t0) / reps
  return { value: first, ms }
}

function benchOne(
  s: WasmEvalSession,
  prog: WFunc | WModule,
  args: bigint[],
  memInit: bigint[],
  reps: number,
): { value: bigint; craneliftMs: number; v8Ms: number; wasmBytes: number; memOut: bigint[] } {
  const h = "fns" in prog ? buildWModule(s, prog) : buildWFunc(s, prog)
  const wasmBuf = s.wasmEmitBytes(h)
  if (!wasmBuf) throw new Error("wasmEmitBytes returned null")
  const wasmBytes = wasmBuf.byteLength

  // Measure Cranelift JIT: when `memInit` is large, use `wasmMeasure` so timing happens in-process
  // inside Rust without per-rep JS<->N-API decimal-string marshaling of linear memory!
  let value: bigint
  let craneliftMs: number
  let memOut: bigint[]
  if (memInit.length > 64) {
    const m = s.wasmMeasure(h, args, memInit, 100_000_000n, reps)
    if (!m || m.status !== "Done" || !m.agree || m.jitNs == null) {
      throw new Error(`Cranelift measure failed: status=${m?.status} agree=${m?.agree} err=${m?.jitError}`)
    }
    value = BigInt(m.value)
    craneliftMs = m.jitNs / 1e6
    memOut = m.memOut.map(BigInt)
  } else {
    const w0 = s.wasmRunJit(h, args, memInit)
    if (!w0 || w0.status !== "Done") throw new Error(`Cranelift failed: ${w0?.status}`)
    const t0 = performance.now()
    for (let r = 0; r < reps; r++) s.wasmRunJit(h, args, memInit)
    craneliftMs = (performance.now() - t0) / reps
    value = BigInt(w0.value)
    memOut = w0.memOut.map(BigInt)
  }

  // V8 Wasm SIMD
  const v8 = runV8Wasm(wasmBuf, args, memInit, reps)
  if (v8.value !== value) {
    throw new Error(`Cranelift (${value}) != V8 (${v8.value})`)
  }
  return { value, craneliftMs, v8Ms: v8.ms, wasmBytes, memOut }
}

const fmtMs = (ms: number) => +ms.toFixed(3)

/// Run all 10 single-threaded CLBG benchmarks (including scalar vs SIMD pairs!) and verify exact outputs.
export function runAllClbgBenchmarks(s: WasmEvalSession): ClbgEntryResult[] {
  const results: ClbgEntryResult[] = []

  // 1. n-body (N=50_000 steps)
  {
    const N = 50_000
    const tJ = performance.now(); const refE = refNbody(N); const jsMs = performance.now() - tJ
    const init = nbodyInitMem()
    const sc = benchOne(s, wasmNbodyScalar(), [BigInt(N)], init, 3)
    const si = benchOne(s, wasmNbodySimd(), [BigInt(N)], init, 3)
    const okSc = Math.abs(bitsToF64(sc.value) - refE) < 1e-11
    const okSi = Math.abs(bitsToF64(si.value) - refE) < 1e-11
    results.push({ benchmark: "n-body", variant: "scalar f64", params: "50k steps", verified: okSc, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(sc.craneliftMs), v8WasmMs: fmtMs(sc.v8Ms), wasmBytes: sc.wasmBytes, speedupVsJs: +(jsMs / Math.max(sc.craneliftMs, 0.0001)).toFixed(2) })
    results.push({ benchmark: "n-body", variant: "SIMD f64x2", params: "50k steps", verified: okSi, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(si.craneliftMs), v8WasmMs: fmtMs(si.v8Ms), wasmBytes: si.wasmBytes, speedupVsJs: +(jsMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2), simdSpeedup: +(sc.craneliftMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 2. mandelbrot (N=400 × 400)
  {
    const N = 400
    const tJ = performance.now(); const refC = refMandelbrot(N); const jsMs = performance.now() - tJ
    const sc = benchOne(s, wasmMandelbrotScalar(), [BigInt(N)], [], 3)
    const si = benchOne(s, wasmMandelbrotSimd(), [BigInt(N)], [], 3)
    results.push({ benchmark: "mandelbrot", variant: "scalar f64", params: "400×400", verified: Number(sc.value) === refC, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(sc.craneliftMs), v8WasmMs: fmtMs(sc.v8Ms), wasmBytes: sc.wasmBytes, speedupVsJs: +(jsMs / Math.max(sc.craneliftMs, 0.0001)).toFixed(2) })
    results.push({ benchmark: "mandelbrot", variant: "SIMD f64x2+bitmask", params: "400×400", verified: Number(si.value) === refC, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(si.craneliftMs), v8WasmMs: fmtMs(si.v8Ms), wasmBytes: si.wasmBytes, speedupVsJs: +(jsMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2), simdSpeedup: +(sc.craneliftMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 3. spectral-norm (N=400)
  {
    const N = 400
    const tJ = performance.now(); const refS = refSpectralNorm(N); const jsMs = performance.now() - tJ
    const sc = benchOne(s, wasmSpectralNormScalar(N), [BigInt(N)], [], 3)
    const si = benchOne(s, wasmSpectralNormSimd(N), [BigInt(N)], [], 3)
    results.push({ benchmark: "spectral-norm", variant: "scalar f64", params: "N=400", verified: Math.abs(bitsToF64(sc.value) - refS) < 1e-11, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(sc.craneliftMs), v8WasmMs: fmtMs(sc.v8Ms), wasmBytes: sc.wasmBytes, speedupVsJs: +(jsMs / Math.max(sc.craneliftMs, 0.0001)).toFixed(2) })
    results.push({ benchmark: "spectral-norm", variant: "SIMD f64x2", params: "N=400", verified: Math.abs(bitsToF64(si.value) - refS) < 1e-11, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(si.craneliftMs), v8WasmMs: fmtMs(si.v8Ms), wasmBytes: si.wasmBytes, speedupVsJs: +(jsMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2), simdSpeedup: +(sc.craneliftMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 4. fannkuch-redux (N=9 -> 362,880 perms!)
  {
    const N = 9
    const tJ = performance.now(); const refF = refFannkuch(N); const jsMs = performance.now() - tJ
    const want = (BigInt.asUintN(32, BigInt(refF.checksum)) << 32n) | BigInt(refF.maxFlips)
    const sc = benchOne(s, wasmFannkuchScalar(), [BigInt(N)], [], 2)
    const si = benchOne(s, wasmFannkuchSimd(), [BigInt(N)], fannkuchSimdInitMem(), 2)
    results.push({ benchmark: "fannkuch-redux", variant: "scalar Load8U/Store8", params: "N=9 (362k perms)", verified: sc.value === want, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(sc.craneliftMs), v8WasmMs: fmtMs(sc.v8Ms), wasmBytes: sc.wasmBytes, speedupVsJs: +(jsMs / Math.max(sc.craneliftMs, 0.0001)).toFixed(2) })
    results.push({ benchmark: "fannkuch-redux", variant: "SIMD i8x16.swizzle", params: "N=9 (362k perms)", verified: si.value === want, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(si.craneliftMs), v8WasmMs: fmtMs(si.v8Ms), wasmBytes: si.wasmBytes, speedupVsJs: +(jsMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2), simdSpeedup: +(sc.craneliftMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 5. binary-trees (depth=14)
  {
    const D = 14
    const tJ = performance.now(); const refB = refBinaryTrees(D); const jsMs = performance.now() - tJ
    const bt = benchOne(s, wasmBinaryTreesArena(1 << 18), [BigInt(D)], [], 2)
    results.push({ benchmark: "binary-trees", variant: "linear-mem bump arena", params: "depth=14", verified: Number(bt.value) === refB, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(bt.craneliftMs), v8WasmMs: fmtMs(bt.v8Ms), wasmBytes: bt.wasmBytes, speedupVsJs: +(jsMs / Math.max(bt.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 6. fasta (N=65,536 bytes)
  const fastaN = 65536
  let dnaBuf: Uint8Array
  {
    const tJ = performance.now(); dnaBuf = refFastaBytes(fastaN); const jsMs = performance.now() - tJ
    let refSum = 0; for (const b of dnaBuf) refSum += b
    const fa = benchOne(s, wasmFasta(fastaN), [BigInt(fastaN)], fastaInitMem(fastaN), 3)
    results.push({ benchmark: "fasta", variant: "LCG + f64 LUT + Store8", params: "64 KiB", verified: Number(fa.value) === refSum, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(fa.craneliftMs), v8WasmMs: fmtMs(fa.v8Ms), wasmBytes: fa.wasmBytes, speedupVsJs: +(jsMs / Math.max(fa.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 7. reverse-complement (64 KiB pure ACGT DNA buffer, scalar vs 16-byte SIMD swizzle!)
  {
    const acgt = new Uint8Array(fastaN)
    const bases = [65, 67, 71, 84] // A, C, G, T
    for (let i = 0; i < fastaN; i++) acgt[i] = bases[(i * 7 + (i >> 3)) & 3]!
    const tJ = performance.now(); const refRC = refRevComp(acgt); const jsMs = performance.now() - tJ
    const words = 32 + fastaN / 8
    const expectedWords = packBytesToWords(refRC, 32, words)
    const checkWords = (memOut: bigint[]) => {
      for (let w = 32; w < words; w++) if (memOut[w] !== expectedWords[w]) return false
      return true
    }
    // Scalar LUT mem
    const scMem = packBytesToWords(acgt, 32, words)
    const lut = new Uint8Array(256)
    for (let i = 0; i < 256; i++) lut[i] = i
    lut[65] = 84; lut[84] = 65; lut[67] = 71; lut[71] = 67
    for (let i = 0; i < 256; i++) scMem[i >> 3] = (scMem[i >> 3] ?? 0n) | (BigInt(lut[i]!) << BigInt((i & 7) * 8))
    const sc = benchOne(s, wasmRevCompScalar(fastaN), [BigInt(fastaN)], scMem, 10)
    // SIMD mem: compLut16 indexed by (ascii & 0x0f): 1->T(84), 3->G(71), 4->A(65), 7->C(67)
    const siMem = packBytesToWords(acgt, 32, words)
    const comp16 = new Uint8Array(16)
    comp16[1] = 84; comp16[3] = 71; comp16[4] = 65; comp16[7] = 67
    const rev16 = new Uint8Array(Array.from({ length: 16 }, (_, i) => 15 - i))
    const m0f = new Uint8Array(16).fill(0x0f)
    const put16 = (wOff: number, arr: Uint8Array) => {
      for (let i = 0; i < 16; i++) siMem[wOff + (i >> 3)] = (siMem[wOff + (i >> 3)] ?? 0n) | (BigInt(arr[i]!) << BigInt((i & 7) * 8))
    }
    put16(0, comp16); put16(2, rev16); put16(4, m0f)
    const si = benchOne(s, wasmRevCompSimd(fastaN), [BigInt(fastaN / 8)], siMem, 10)
    results.push({ benchmark: "reverse-complement", variant: "scalar Load8U LUT", params: "64 KiB", verified: checkWords(sc.memOut), jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(sc.craneliftMs), v8WasmMs: fmtMs(sc.v8Ms), wasmBytes: sc.wasmBytes, speedupVsJs: +(jsMs / Math.max(sc.craneliftMs, 0.0001)).toFixed(2) })
    results.push({ benchmark: "reverse-complement", variant: "SIMD i8x16.swizzle ×2", params: "64 KiB", verified: checkWords(si.memOut), jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(si.craneliftMs), v8WasmMs: fmtMs(si.v8Ms), wasmBytes: si.wasmBytes, speedupVsJs: +(jsMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2), simdSpeedup: +(sc.craneliftMs / Math.max(si.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 8. k-nucleotide (64 KiB ACGT buffer, 6-mer frequency count via open-addressing hash table)
  {
    const acgt = new Uint8Array(fastaN)
    const bases = [65, 67, 71, 84]
    for (let i = 0; i < fastaN; i++) acgt[i] = bases[(i * 13 + (i >> 4)) & 3]!
    const target = "GGTATT"
    const tJ = performance.now(); const refK = refKNucleotide(acgt, 6, target); const jsMs = performance.now() - tJ
    const tableBase = fastaN / 8 + 16
    const mem = packBytesToWords(acgt, 0, tableBase + 16384 * 2)
    const kn = benchOne(s, wasmKNucleotide(tableBase), [BigInt(fastaN), 6n, encodeDna2Bit(target)], mem, 3)
    results.push({ benchmark: "k-nucleotide", variant: "2-bit rolling + HT", params: "64 KiB, 6-mer", verified: Number(kn.value) === refK, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(kn.craneliftMs), v8WasmMs: fmtMs(kn.v8Ms), wasmBytes: kn.wasmBytes, speedupVsJs: +(jsMs / Math.max(kn.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 9. pidigits (N=200 exact digits of pi)
  {
    const N = 200
    const tJ = performance.now(); const refPi = refPidigits(N); const jsMs = performance.now() - tJ
    let refSum = 0; for (const ch of refPi) refSum += ch.charCodeAt(0) - 48
    const pi = benchOne(s, wasmPidigitsSpigot(N), [BigInt(N)], [], 3)
    // Verify exact digit string written into memory bytes 0..N
    let gotPi = ""
    for (let i = 0; i < N; i++) gotPi += String.fromCharCode(Number((pi.memOut[i >> 3]! >> BigInt((i & 7) * 8)) & 0xffn))
    results.push({ benchmark: "pidigits", variant: "linear-mem spigot", params: "200 digits", verified: gotPi === refPi && Number(pi.value) === refSum, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(pi.craneliftMs), v8WasmMs: fmtMs(pi.v8Ms), wasmBytes: pi.wasmBytes, speedupVsJs: +(jsMs / Math.max(pi.craneliftMs, 0.0001)).toFixed(2) })
  }

  // 10. regex-redux (64 KiB DNA buffer, `agggtaaa|tttaccct` rolling 64-bit SWAR matcher)
  {
    const buf = new Uint8Array(fastaN)
    const pat = Buffer.from("AGGGtaaa")
    for (let i = 0; i < fastaN; i++) buf[i] = [65, 67, 71, 84][i & 3]!
    for (let p = 100; p + 8 < fastaN; p += 997) buf.set(pat, p)
    const tJ = performance.now(); const refR = refRegexRedux(buf); const jsMs = performance.now() - tJ
    const mem = packBytesToWords(buf, 0, Math.ceil(fastaN / 8) + 2)
    const rx = benchOne(s, wasmRegexRedux(fastaN), [BigInt(fastaN)], mem, 5)
    results.push({ benchmark: "regex-redux", variant: "64-bit rolling DFA", params: "64 KiB", verified: Number(rx.value) === refR, jsRefMs: fmtMs(jsMs), craneliftMs: fmtMs(rx.craneliftMs), v8WasmMs: fmtMs(rx.v8Ms), wasmBytes: rx.wasmBytes, speedupVsJs: +(jsMs / Math.max(rx.craneliftMs, 0.0001)).toFixed(2) })
  }

  return results
}

/// Record CLBG benchmark views into a `GraphStore` as content-addressed `ViewCodeNode`s + `refines` edges
/// and return the 2D Pareto frontier (`jitNs` vs `wasmBytes`) per benchmark.
export function recordClbgParetoInGraph(
  store: GraphStore,
  rows: ClbgEntryResult[],
): Map<string, ClbgEntryResult[]> {
  const cranelift = store.ensureExternalMachine("ext:wasm-cranelift", "wasm-cranelift")
  const dispMach = store.ensureExternalMachine("target:disp", "disp")
  const byBench = new Map<string, ClbgEntryResult[]>()
  for (const r of rows) {
    const list = byBench.get(r.benchmark) ?? []
    list.push(r)
    byBench.set(r.benchmark, list)
  }

  const frontier = new Map<string, ClbgEntryResult[]>()
  for (const [bench, variants] of byBench) {
    const specId = computeNodeId("term:clbg-spec", { benchmark: bench })
    store.putNode<TermNode>({
      kind: "term",
      id: specId,
      blobRef: specId,
      byteLen: 0,
      label: `clbg:${bench}`,
    })
    for (const v of variants) {
      const viewId = computeNodeId("view_code:clbg", { bench, variant: v.variant, wasmBytes: v.wasmBytes })
      store.putNode<ViewCodeNode>({
        kind: "view_code",
        id: viewId,
        target: "wasm-0",
        tier: 1,
        arity: 1,
        code: { benchmark: bench, variant: v.variant, params: v.params },
        label: `${bench} (${v.variant})`,
      })
      store.putEdge({
        kind: "refines",
        src: viewId,
        dst: specId,
        srcMachineId: cranelift.id,
        dstMachineId: dispMach.id,
        status: {
          tag: "open",
          testsPassed: v.verified ? 1 : 0,
          certKind: "bounded-exhaustive",
        },
        metrics: {
          jitNs: Math.round(v.craneliftMs * 1e6),
          wasmBytes: v.wasmBytes,
        },
        meta: { specName: `clbg:${bench}`, variant: v.variant, simdSpeedup: v.simdSpeedup },
      }, `clbg:${bench}`)
    }
    // 2D Pareto frontier minimizing (craneliftMs, wasmBytes)
    const pareto = variants.filter(a =>
      !variants.some(b =>
        b !== a &&
        b.craneliftMs <= a.craneliftMs &&
        b.wasmBytes <= a.wasmBytes &&
        (b.craneliftMs < a.craneliftMs || b.wasmBytes < a.wasmBytes),
      ),
    )
    frontier.set(bench, pareto)
  }
  return frontier
}
