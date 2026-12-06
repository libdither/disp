// Tests for Tracks C, D, and E2:
//   - Track C: live Disp kernel certification (`Wasm.certify_u64_codec` + `Wasm.certify_u64_core`) across all 11 U64 ops
//   - Track D: 3-way verified Tier-2 checker views (`T_0` `seed_engine` + `T_1` `app_lookup`, `app_put`, `raw_occurs`,
//              `ext_get`, `ext_put`) and real end-to-end `T_0` checking of `lib/kernel/soundness_cert.disp`
//   - Track E2: unboxed `U64` multi-op DAG pipeline fusion (`compileUnboxedNatPipeline`) correctness, overflow/domain
//               traps, and speedup over per-op `Nat <-> U64` round-trips.

import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { afterEach, describe, expect, it } from "vitest"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { RefinementStore } from "../src/opt/store.js"
import { createOptInstaller } from "../src/run.js"
import { buildWFunc, type WFunc } from "../evaluators/wasm-eval/flywheel/ast.js"
import { populateKernelAutoViews, populateSeedAutoViews } from "../evaluators/wasm-eval/flywheel/kernel-accel.js"
import {
  KERNEL_CERTIFIABLE_U64_OPS,
  U64Expr,
  certifyU64ReprOpInKernel,
  compileUnboxedNatPipeline,
  u64BackedNatCandidates,
} from "../evaluators/wasm-eval/flywheel/representations.js"

const tempDirs: string[] = []
function makeTempDir(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tempDirs.push(dir)
  return dir
}

afterEach(() => {
  while (tempDirs.length > 0) {
    rmSync(tempDirs.pop()!, { recursive: true, force: true })
  }
})

function makeNat(s: WasmEvalSession, n: number): number {
  let cur = s.leaf()
  for (let i = 0; i < n; i++) cur = s.fork(s.leaf(), cur)
  return cur
}

describe("Tracks C, D, E2: Kernel-certified U64 ops, checker acceleration, and unboxed U64 pipeline fusion", () => {
  it.skipIf(!wasmEvalAvailable())(
    "Track C: certifies all 11 guarded Nat <-> U64 ops live in the Disp kernel and rejects unknown ops",
    () => {
      const s = wasmEvalBackend.createSession() as WasmEvalSession
      try {
        for (const op of KERNEL_CERTIFIABLE_U64_OPS) {
          const r = certifyU64ReprOpInKernel(s, `u64:${op}`)
          expect(r.certified, `op ${op} should certify`).toBe(true)
          expect(r.certName).toBe(`Wasm.certify_u64_repr_op:${op}`)
        }
        expect(certifyU64ReprOpInKernel(s, "u64:pow").certified).toBe(false)
        expect(certifyU64ReprOpInKernel(s, "nonexistent").certified).toBe(false)
      } finally {
        s.dispose()
      }
    },
    60000,
  )

  it.skipIf(!wasmEvalAvailable())(
    "Track D: auto-compiles and auto-installs T_0 seed_engine + T_1 hot checker views",
    () => {
      const storeDir = makeTempDir("disp-track-d-")
      const store = new RefinementStore(storeDir)
      const kPop = populateKernelAutoViews(store, {
        certifyCoreInKernel: false,
        includeBroadAuto: true,
        includeOuterLoop: false,
        breakEvenOnly: false,
      })
      const sPop = populateSeedAutoViews(store, {
        certifyInKernel: true,
        verifyCompilerTheorem: false,
      })

      for (const req of ["app_lookup", "app_put", "ext_get", "ext_put"]) {
        expect(kPop.entries.some(e => e.name === req), `missing T_1 view ${req}`).toBe(true)
      }
      expect(sPop.entries.some(e => e.name === "seed_engine")).toBe(true)
      expect(sPop.entries.find(e => e.name === "seed_engine")?.proofKind).toBe("kernel-certified")

      // End-to-end verification of `lib/kernel/soundness_cert.disp` via `T_0` with kernel-certified `seed_engine`
      // under `strictKernel: true`: pure Disp takes millions of steps; with certified `seed_engine` WTModule <200k steps!
      const s = wasmEvalBackend.createSession({ strictKernel: true }) as WasmEvalSession
      try {
        const installer = createOptInstaller(s as unknown as Session<Tree>, {
          objective: "x86-latency",
          storeDir,
        })
        expect(installer).not.toBeNull()
        const prevVerifyCache = process.env.DISP_VERIFY_CACHE
        process.env.DISP_VERIFY_CACHE = "0"
        try {
          parseProgram(
            `open use "${resolve("lib/kernel/soundness_cert.disp")}"\n`,
            resolve("_track_d_t0_verify.disp"),
            { session: s as unknown as Session<Tree>, onItem: installer!.onParseItem },
          )
        } finally {
          if (prevVerifyCache === undefined) delete process.env.DISP_VERIFY_CACHE
          else process.env.DISP_VERIFY_CACHE = prevVerifyCache
        }
        expect(installer!.installed.some(x => x.startsWith("seed.seed_engine(") || x.startsWith("seed_engine("))).toBe(true)
        // Loading `lib/kernel/{world,engine,kernel}.disp` + `extensions.disp` + concrete claims takes ~220k steps;
        // `T_0` checking all 48 entries with certified zero-stack `seed_engine` adds ~15k steps with 0 fallbacks.
        expect(s.wasmCounters().morphismFallbacks).toBe(0)
        expect(s.stats!().steps).toBeLessThan(300_000)
      } finally {
        s.dispose()
      }
    },
    60000,
  )

  it.skipIf(!wasmEvalAvailable())(
    "Track E2: compiles fused unboxed U64 pipelines, traps on overflow/off-domain, and beats per-op round-trips",
    () => {
      const s = wasmEvalBackend.createSession() as WasmEvalSession
      try {
        const decls = parseProgram(
          `open use raw "lib/prelude.disp"
open use raw "lib/nat.disp"
_p1 := {a, b, c} => Nat.add(Nat.mul(a, b), Nat.dbl(c))
_p2 := {a, b, c} => Nat.le(Nat.add(Nat.mul(a, a), Nat.mul(b, b)), Nat.mul(c, c))
_p3 := {a, b, c} => if (Nat.lt(a, b)) { Nat.min(Nat.dist(a, b), Nat.saturating_sub(b, c)) } else { Nat.max(Nat.halve(a), Nat.saturating_sub(a, c)) }
`,
          resolve("_track_e2_specs.disp"),
          { session: s as unknown as Session<Tree> },
        )
        const byName = new Map(
          decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
        )
        const app3 = (fn: number, a: number, b: number, c: number) =>
          s.apply(s.apply(s.apply(fn, makeNat(s, a)), makeNat(s, b)), makeNat(s, c))

        // Pipeline 1: (a * b) + dbl(c)
        const p1Fn = compileUnboxedNatPipeline({
          arity: 3,
          retKind: "nat",
          expr: U64Expr.add(U64Expr.mul(U64Expr.arg(0), U64Expr.arg(1)), U64Expr.dbl(U64Expr.arg(2))),
        })
        const p1Prog = buildWFunc(s, p1Fn)
        for (const [a, b, c] of [[0, 0, 0], [3, 4, 5], [7, 9, 12], [0, 15, 6]]) {
          const exp = app3(byName.get("_p1")!, a, b, c)
          const m = s.wasmMeasureTree(p1Prog, [makeNat(s, a), makeNat(s, b), makeNat(s, c)], [], 200_000)!
          expect(m.status).toBe("Done")
          expect(m.agree).toBe(true)
          expect(s.equal!(m.valueHandle, exp)).toBe(true)
        }
        // Off-domain & overflow traps
        expect(s.wasmMeasureTree(p1Prog, [s.stem(s.leaf()), makeNat(s, 1), makeNat(s, 1)], [], 10_000)?.status).toBe("Trap")
        const overflowMul = compileUnboxedNatPipeline({
          arity: 1,
          retKind: "nat",
          expr: U64Expr.mul(U64Expr.lit(1n << 40n), U64Expr.lit(1n << 40n)),
        })
        expect(s.wasmMeasureTree(buildWFunc(s, overflowMul), [makeNat(s, 0)], [], 10_000)?.status).toBe("Trap")
        const overflowAdd = compileUnboxedNatPipeline({
          arity: 1,
          retKind: "nat",
          expr: U64Expr.add(U64Expr.lit((1n << 64n) - 1n), U64Expr.lit(1n)),
        })
        expect(s.wasmMeasureTree(buildWFunc(s, overflowAdd), [makeNat(s, 0)], [], 10_000)?.status).toBe("Trap")
        const overflowDbl = compileUnboxedNatPipeline({
          arity: 1,
          retKind: "nat",
          expr: U64Expr.dbl(U64Expr.lit(1n << 63n)),
        })
        expect(s.wasmMeasureTree(buildWFunc(s, overflowDbl), [makeNat(s, 0)], [], 10_000)?.status).toBe("Trap")

        // Pipeline 2: Pythagorean check `a*a + b*b <= c*c` (retKind = "bool": zero intermediate Nat allocation!)
        const p2Fn = compileUnboxedNatPipeline({
          arity: 3,
          retKind: "bool",
          expr: U64Expr.le(
            U64Expr.add(U64Expr.mul(U64Expr.arg(0), U64Expr.arg(0)), U64Expr.mul(U64Expr.arg(1), U64Expr.arg(1))),
            U64Expr.mul(U64Expr.arg(2), U64Expr.arg(2)),
          ),
        })
        const p2Prog = buildWFunc(s, p2Fn)
        for (const [a, b, c] of [[3, 4, 5], [3, 4, 4], [5, 12, 13], [8, 15, 16], [0, 0, 0]]) {
          const exp = app3(byName.get("_p2")!, a, b, c)
          const m = s.wasmMeasureTree(p2Prog, [makeNat(s, a), makeNat(s, b), makeNat(s, c)], [], 200_000)!
          expect(m.status).toBe("Done")
          expect(m.agree).toBe(true)
          expect(s.equal!(m.valueHandle, exp)).toBe(true)
        }

        // Benchmark fused vs unfused per-op `u64:mul`/`u64:add`/`u64:le` round-trips on (40, 30, 50)
        const findCand = (label: string): WFunc => u64BackedNatCandidates({ arity: 2 }).find(c => c.label === label)!.fn
        const mulProg = buildWFunc(s, findCand("u64:mul"))
        const addProg = buildWFunc(s, findCand("u64:add"))
        const leProg = buildWFunc(s, findCand("u64:le"))
        const a40 = makeNat(s, 40)
        const b30 = makeNat(s, 30)
        const c50 = makeNat(s, 50)

        const fusedM = s.wasmMeasureTree(p2Prog, [a40, b30, c50], [], 500_000, 50)!
        const mAA = s.wasmMeasureTree(mulProg, [a40, a40], [], 500_000, 50)!
        const mBB = s.wasmMeasureTree(mulProg, [b30, b30], [], 500_000, 50)!
        const mCC = s.wasmMeasureTree(mulProg, [c50, c50], [], 500_000, 50)!
        const mSum = s.wasmMeasureTree(addProg, [mAA.valueHandle, mBB.valueHandle], [], 500_000, 50)!
        const mLe = s.wasmMeasureTree(leProg, [mSum.valueHandle, mCC.valueHandle], [], 500_000, 50)!
        expect(s.equal!(fusedM.valueHandle, mLe.valueHandle)).toBe(true)
        const unfusedOps = mAA.ops + mBB.ops + mCC.ops + mSum.ops + mLe.ops
        const unfusedJitNs = (mAA.jitNs ?? 0) + (mBB.jitNs ?? 0) + (mCC.jitNs ?? 0) + (mSum.jitNs ?? 0) + (mLe.jitNs ?? 0)
        // Unfused allocates & decodes 1600 + 900 + 2500 + 2500 = 7500 intermediate Nat nodes; fused allocates 0!
        expect(unfusedOps / fusedM.ops).toBeGreaterThan(50)
        expect(unfusedJitNs / (fusedM.jitNs ?? 1)).toBeGreaterThan(20)

        // Pipeline 3: branching `ite` with `lt`, `min`, `max`, `dist`, `halve`, `sat_sub`
        const p3Fn = compileUnboxedNatPipeline({
          arity: 3,
          retKind: "nat",
          expr: U64Expr.ite(
            U64Expr.lt(U64Expr.arg(0), U64Expr.arg(1)),
            U64Expr.min(U64Expr.dist(U64Expr.arg(0), U64Expr.arg(1)), U64Expr.satSub(U64Expr.arg(1), U64Expr.arg(2))),
            U64Expr.max(U64Expr.halve(U64Expr.arg(0)), U64Expr.satSub(U64Expr.arg(0), U64Expr.arg(2))),
          ),
        })
        const p3Prog = buildWFunc(s, p3Fn)
        for (const [a, b, c] of [[2, 9, 4], [2, 9, 15], [10, 4, 3], [10, 10, 8], [0, 0, 0]]) {
          const exp = app3(byName.get("_p3")!, a, b, c)
          const m = s.wasmMeasureTree(p3Prog, [makeNat(s, a), makeNat(s, b), makeNat(s, c)], [], 200_000)!
          expect(m.status).toBe("Done")
          expect(m.agree).toBe(true)
          expect(s.equal!(m.valueHandle, exp)).toBe(true)
        }
      } finally {
        s.dispose()
      }
    },
    60000,
  )
})
