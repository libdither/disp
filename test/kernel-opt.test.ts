// Tests for Tier-2 Wasm-0/1 `advance_ev` kernel stepper & `RefinementStore` integration:
//   1. 4-way differential parity (pure Disp == graded == Cranelift JIT == V8) + `egg 0.11` polish
//   2. End-to-end `RefinementStore` -> `src/run.ts --opt-objective=x86-latency` acceleration & `--strict-kernel` gating
//   3. Zero-fallback live Stage-3 certification (`certifyValPrimitives`) + Merkle-hash invalidation

import { describe, it, expect, afterEach } from "vitest"
import { spawnSync } from "node:child_process"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { defaultBackendName, isCI } from "../src/eval/registry.js"
import { encodeWasmProgram, isWFunc, isWModule } from "../src/eval/wasm-ast.js"
import { RefinementStore, hashTreeHandle } from "../src/opt/store.js"
import { VAL_L1_PRIMITIVES, certifyValPrimitives } from "../evaluators/wasm-eval/flywheel/inline.js"
import {
  loadAdvanceEvHandles,
  recordAdvanceEvToStore,
  verifyAdvanceEvMorphism,
} from "../evaluators/wasm-eval/flywheel/kernel-opt.js"

const tmpDirs: string[] = []
function makeTempStoreDir(): string {
  const d = mkdtempSync(join(tmpdir(), "disp-kopt-"))
  tmpDirs.push(d)
  return d
}

afterEach(() => {
  while (tmpDirs.length > 0) {
    rmSync(tmpDirs.pop()!, { recursive: true, force: true })
  }
})

describe.skipIf(!wasmEvalAvailable())("Kernel advance_ev Wasm-0/1 stepper & RefinementStore", () => {
  it("passes 4-way differential verification (Disp == graded == Cranelift JIT == V8) with egg polish", async () => {
    const s = wasmEvalBackend.createSession()
    try {
      const h = loadAdvanceEvHandles(s)
      // Pin EV_FAST_CONSTS layout against live kernel handles
      const c0 = s.classify!(h.evFastConsts)
      expect(c0.tag).toBe("fork")
      if (c0.tag === "fork") {
        expect(s.equal!(c0.left, h.valTreeEq)).toBe(true)
        const c1 = s.classify!(c0.right)
        expect(c1.tag).toBe("fork")
        if (c1.tag === "fork") {
          expect(s.equal!(c1.left, h.vDriveType)).toBe(true)
          const c2 = s.classify!(c1.right)
          expect(c2.tag).toBe("fork")
          if (c2.tag === "fork") {
            expect(s.equal!(c2.left, h.valAsApply)).toBe(true)
            const c3 = s.classify!(c2.right)
            expect(c3.tag).toBe("fork")
            if (c3.tag === "fork") {
              expect(s.equal!(c3.left, h.valPrimApply)).toBe(true)
            }
          }
        }
      }

      const report = await verifyAdvanceEvMorphism(s, { eggPolish: true })
      expect(report.failures).toEqual([])
      expect(report.casesChecked).toBeGreaterThanOrEqual(45)
      expect(report.passed).toBe(report.casesChecked)
      expect(report.wasmBytes).toBeGreaterThan(0)
      expect(report.eggRulesUsed.length).toBeGreaterThan(0)
    } finally {
      s.dispose()
    }
  }, 60_000)

  it("persists to RefinementStore, accelerates src/run.ts --opt-objective=x86-latency, and obeys --strict-kernel", async () => {
    const dir = makeTempStoreDir()
    const store = new RefinementStore(dir)
    const s = wasmEvalBackend.createSession()
    let viewHash = ""
    try {
      const rec = await recordAdvanceEvToStore(store, s, { eggPolish: true })
      viewHash = rec.view.viewHash
      expect(rec.view.specName).toBe("advance_ev")
      expect(rec.view.arity).toBe(4)
      expect(rec.view.proof.kind).toBe("bounded-exhaustive")
      expect(rec.view.metrics.wasmBytes).toBeGreaterThan(0)
    } finally {
      s.dispose()
    }

    // 1. Accelerated run via RefinementStore (zero hardcoded hooks in src/)
    const runOpt = spawnSync(
      process.execPath,
      [
        resolve("node_modules/tsx/dist/cli.mjs"),
        resolve("src/run.ts"),
        "--evaluator=wasm-eval",
        "--opt-objective=x86-latency",
        `--opt-store=${dir}`,
        "--stats",
        resolve("lib/kernel/tests/kernel.test.disp"),
      ],
      { encoding: "utf-8", env: { ...process.env, DISP_MEMO_CACHE: "0" } },
    )
    expect(runOpt.status, runOpt.stderr).toBe(0)
    expect(runOpt.stdout).toContain("passed: 170, failed: 0 [wasm-eval]")
    expect(runOpt.stderr).toContain("[opt] objective=x86-latency: installed 1 view(s)")
    expect(runOpt.stderr).toContain(`advance_ev(${viewHash.slice(0, 8)})`)
    const stepsMatch = runOpt.stdout.match(/steps=(\d+)/)
    expect(stepsMatch).not.toBeNull()
    expect(Number(stepsMatch![1])).toBeLessThan(10_000_000)

    // 2. --strict-kernel refuses bounded-exhaustive advance_ev and still passes
    const runStrict = spawnSync(
      process.execPath,
      [
        resolve("node_modules/tsx/dist/cli.mjs"),
        resolve("src/run.ts"),
        "--evaluator=wasm-eval",
        "--strict-kernel",
        "--opt-objective=x86-latency",
        `--opt-store=${dir}`,
        resolve("lib/kernel/tests/kernel.test.disp"),
      ],
      { encoding: "utf-8", env: { ...process.env, DISP_MEMO_CACHE: "0" } },
    )
    expect(runStrict.status, runStrict.stderr).toBe(0)
    expect(runStrict.stdout).toContain("passed: 170, failed: 0 [wasm-eval]")
    expect(runStrict.stderr).toContain("installed 0 view(s), skipped-strict=1")
  }, 90_000)

  it("runs Stage-3 certifyValPrimitives via RefinementStore with zero morphism fallbacks", async () => {
    const dir = makeTempStoreDir()
    const store = new RefinementStore(dir)

    // Populate store in session 1
    const s1 = wasmEvalBackend.createSession()
    let expectedHash = ""
    try {
      const rec = await recordAdvanceEvToStore(store, s1, { eggPolish: true })
      expectedHash = rec.specHash
    } finally {
      s1.dispose()
    }

    // Install by Merkle SHA-256 in a fresh session 2 and run Stage-3 Val.* certification
    const s2 = wasmEvalBackend.createSession()
    try {
      const h = loadAdvanceEvHandles(s2)
      expect(hashTreeHandle(s2, h.advanceEv)).toBe(expectedHash)
      const rep = store.installForBindings(
        s2,
        [{ name: "advance_ev", handle: h.advanceEv }],
        "x86-latency",
        (handle, view) => {
          if (!isWFunc(view.code) && !isWModule(view.code)) return false
          return s2.registerWasmMorphism(handle, encodeWasmProgram(s2, view.code), view.arity, view.proof.kind)
        },
        { target: "wasm-0", tier: 2 },
      )
      expect(rep.hits.map(x => x.name)).toEqual(["advance_ev"])

      const subset = VAL_L1_PRIMITIVES.filter(p =>
        ["Val.conc", "Val.is_conc", "Val.is_sym", "Val.fork", "Val.k_shaped"].includes(p.name),
      )
      const certs = certifyValPrimitives(s2, subset)
      expect(certs.length).toBe(5)
      for (const c of certs) {
        expect(c.certified, `${c.name}: ${c.reason ?? ""}`).toBe(true)
      }
      const ctrs = s2.wasmCounters()
      expect(ctrs.morphismHits).toBeGreaterThan(0)
      expect(ctrs.morphismFallbacks).toBe(0)
    } finally {
      s2.dispose()
    }
  }, 60_000)

  it("defaults to wasm-eval locally when built, and falls back to rust-eager-native under CI=true", () => {
    if (!isCI) expect(defaultBackendName).toBe("wasm-eval")
    const dir = makeTempStoreDir()
    const probe = join(dir, "tiny.disp")
    writeFileSync(probe, `test t = t\n`)
    const localRun = spawnSync(
      process.execPath,
      [resolve("node_modules/tsx/dist/cli.mjs"), resolve("src/run.ts"), probe],
      { encoding: "utf-8", env: { ...process.env, CI: "", DISP_MEMO_CACHE: "0" } },
    )
    expect(localRun.status, localRun.stderr).toBe(0)
    expect(localRun.stdout).toContain("passed: 1, failed: 0 [wasm-eval]")

    const ciRun = spawnSync(
      process.execPath,
      [resolve("node_modules/tsx/dist/cli.mjs"), resolve("src/run.ts"), probe],
      { encoding: "utf-8", env: { ...process.env, CI: "true", DISP_MEMO_CACHE: "0" } },
    )
    expect(ciRun.status, ciRun.stderr).toBe(0)
    expect(ciRun.stdout).not.toContain("[wasm-eval]")
  }, 30_000)
})
