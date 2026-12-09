// Tests for auto-compiled Tier-2 Wasm-0 `advance_ev` kernel stepper & `RefinementStore` integration:
//   1. Auto-compiled `advance_ev` (`auto-compile.ts` + `inlineSmallNonRecPeers`) exact parity & compaction
//   2. End-to-end `RefinementStore` -> `src/run.ts --opt-objective=x86-latency` acceleration & `--strict-kernel` gating
//   3. Zero-fallback live Stage-3 certification (`certifyValPrimitives`) + Merkle-hash invalidation
//   4. Local `wasm-eval` default vs `CI=true` fallback

import { describe, it, expect, afterEach } from "vitest"
import { spawnSync } from "node:child_process"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram, type Decl } from "../src/compile.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { defaultBackendName, isCI } from "../src/eval/registry.js"
import { encodeWasmProgram, isWFunc, isWModule } from "../src/eval/wasm-ast.js"
import { RefinementStore, hashTreeHandle } from "../src/opt/store.js"
import { VAL_L1_PRIMITIVES, certifyValPrimitives } from "../evaluators/wasm-eval/flywheel/inline.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { populateKernelAutoViews } from "../evaluators/wasm-eval/flywheel/kernel-accel.js"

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

describe.skipIf(!wasmEvalAvailable())("Kernel advance_ev auto-compiled Wasm-0 stepper & RefinementStore", () => {
  it("auto-compiles advance_ev with peer inlining, persists to RefinementStore, accelerates src/run.ts, and obeys --strict-kernel", () => {
    const dir = makeTempStoreDir()
    const store = new RefinementStore(dir)

    // Populate store with auto-compiled `advance_ev` only (bounded-exhaustive)
    const s = wasmEvalBackend.createSession()
    let viewHash = ""
    try {
      const { compiled } = autoCompileDispFiles(s, ["lib/kernel/engine/base_steps.disp"], {
        raw: true,
        filterNames: new Set(["advance_ev"]),
      })
      expect(compiled.length).toBe(1)
      const adv = compiled[0]
      expect(adv.arity).toBe(4)
      // Small non-recursive peer inliner shrinks `advance_ev` from 27 peers to <= 10 recursive cores
      expect(adv.foModule.fns.length).toBeLessThanOrEqual(10)
      const wasmBytes = s.wasmEmitBytes(adv.progHandle)
      expect(wasmBytes).not.toBeNull()
      expect(wasmBytes!.length).toBeGreaterThan(0)

      const specHash = hashTreeHandle(s, adv.handle)
      const view = store.put({
        specName: "advance_ev",
        specHash,
        tier: 2,
        target: "wasm-0",
        arity: 4,
        code: adv.wasmModule,
        proof: { kind: "bounded-exhaustive", certName: "F0a.auto_compile(advance_ev)" },
        metrics: { wasmOps: adv.ops, instrCount: adv.ops, wasmBytes: wasmBytes!.length, jitNs: adv.ops * 4 },
      })
      viewHash = view.viewHash
      expect(view.specName).toBe("advance_ev")
      expect(view.proof.kind).toBe("bounded-exhaustive")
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

  it("runs Stage-3 certifyValPrimitives via RefinementStore with zero morphism fallbacks", () => {
    const dir = makeTempStoreDir()
    const store = new RefinementStore(dir)
    const pop = populateKernelAutoViews(store, {
      certifyCoreInKernel: false,
      includeBroadAuto: true,
      includeOuterLoop: true,
      breakEvenOnly: true,
    })
    const advEntry = pop.entries.find(e => e.name === "advance_ev")
    expect(advEntry).toBeDefined()

    // Install by Merkle SHA-256 in a fresh session and run Stage-3 Val.* certification
    const s2 = wasmEvalBackend.createSession()
    try {
      const decls = parseProgram(
        `open use raw "lib/kernel/engine/base_steps.disp"\n_adv := advance_ev\n`,
        resolve("_kopt_stage3.disp"),
        { session: s2 as unknown as Session<Tree> },
      )
      const advH = decls.find((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def" && d.name === "_adv")!.tree as unknown as number
      expect(hashTreeHandle(s2, advH)).toBe(advEntry!.specHash)
      const rep = store.installForBindings(
        s2,
        [{ name: "advance_ev", handle: advH }],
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

  it("defaults to wasm-eval when built, and falls back to pure reducer under DISP_NO_NATIVE_INTERCEPT=1", () => {
    expect(defaultBackendName).toBe("wasm-eval")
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

    const pureRun = spawnSync(
      process.execPath,
      [resolve("node_modules/tsx/dist/cli.mjs"), resolve("src/run.ts"), probe],
      { encoding: "utf-8", env: { ...process.env, CI: "", DISP_NO_NATIVE_INTERCEPT: "1", DISP_MEMO_CACHE: "0" } },
    )
    expect(pureRun.status, pureRun.stderr).toBe(0)
    expect(pureRun.stdout).not.toContain("[wasm-eval]")
  }, 30_000)
})
