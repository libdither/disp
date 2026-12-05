// Tests for PR "better defaults":
//   1. `src/run.ts` auto-loads cached Tier-2 views locally on `wasm-eval` (`x86-latency`),
//      respects `--opt-objective=none` / `DISP_OPT_OBJECTIVE=none`, and emits a 1-line stderr
//      hint when a hot engine (`advance_ev`, `seed_engine`, `t05_engine`) misses the store.
//   2. `scripts/build-wasm.ts` certifies by default (opt-out with `--no-certify`).
//   3. `scripts/capped.sh` wraps locally and passes through cleanly under `CI=1` / `DISP_NO_CAP=1`.

import { describe, it, expect, afterEach } from "vitest"
import { spawnSync } from "node:child_process"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { RefinementStore, hashTreeHandle } from "../src/opt/store.js"
import { createOptInstaller } from "../src/run.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"

const tmpDirs: string[] = []
function makeTempDir(prefix = "disp-defaults-"): string {
  const d = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(d)
  return d
}

afterEach(() => {
  while (tmpDirs.length > 0) {
    rmSync(tmpDirs.pop()!, { recursive: true, force: true })
  }
})

describe("scripts/capped.sh", () => {
  it("runs commands cleanly locally, under CI=1, and under DISP_NO_CAP=1", () => {
    const script = resolve("scripts/capped.sh")
    for (const [label, extraEnv] of [
      ["local", { CI: "", DISP_NO_CAP: "0", DISP_CAPPED: "0" }],
      ["ci", { CI: "1" }],
      ["nocap", { CI: "", DISP_NO_CAP: "1" }],
    ] as const) {
      const r = spawnSync(script, ["echo", `ok-${label}`], {
        encoding: "utf-8",
        env: { ...process.env, ...extraEnv },
      })
      expect(r.status, `${label}: ${r.stderr}`).toBe(0)
      expect(r.stdout.trim()).toBe(`ok-${label}`)
    }
  })
})

describe.skipIf(!wasmEvalAvailable())("src/run.ts and build-wasm.ts defaults", () => {
  it("auto-loads cached views locally without --opt-objective and respects --opt-objective=none / DISP_OPT_OBJECTIVE=none", () => {
    const dir = makeTempDir()
    const storeDir = join(dir, "store")
    const modFile = join(dir, "id_mod.disp")
    const srcFile = join(dir, "id_test.disp")
    writeFileSync(modFile, `raw {\n  my_id := {x} => x\n}\n`)
    writeFileSync(srcFile, `open use raw "${modFile}"\ntest my_id(t) = t\n`)

    const s = wasmEvalBackend.createSession()
    try {
      const { compiled } = autoCompileDispFiles(s, [modFile], { raw: true, filterNames: new Set(["my_id"]) })
      expect(compiled.length).toBe(1)
      const def = compiled[0]
      const store = new RefinementStore(storeDir)
      store.put({
        specName: "my_id",
        specHash: hashTreeHandle(s, def.handle),
        tier: 2,
        target: "wasm-0",
        arity: def.arity,
        code: def.wasmModule,
        proof: { kind: "bounded-exhaustive", certName: "test" },
        metrics: { wasmOps: def.ops, instrCount: def.ops, jitNs: def.ops * 4 },
      })
    } finally {
      s.dispose()
    }

    const baseEnv = { ...process.env, CI: "", DISP_MEMO_CACHE: "0", DISP_OPT_OBJECTIVE: "" }
    const tsxCli = resolve("node_modules/tsx/dist/cli.mjs")
    const runTs = resolve("src/run.ts")

    // Default local run: auto-installs my_id without --opt-objective
    const autoRun = spawnSync(
      process.execPath,
      [tsxCli, runTs, `--opt-store=${storeDir}`, srcFile],
      { encoding: "utf-8", env: baseEnv },
    )
    expect(autoRun.status, autoRun.stderr).toBe(0)
    expect(autoRun.stdout).toContain("passed: 1, failed: 0 [wasm-eval]")
    expect(autoRun.stderr).toContain("[opt] objective=x86-latency: installed 1 view(s)")
    expect(autoRun.stderr).toContain("my_id(")

    // Opt-out via --opt-objective=none
    const flagOff = spawnSync(
      process.execPath,
      [tsxCli, runTs, "--opt-objective=none", `--opt-store=${storeDir}`, srcFile],
      { encoding: "utf-8", env: baseEnv },
    )
    expect(flagOff.status, flagOff.stderr).toBe(0)
    expect(flagOff.stderr).not.toContain("[opt] objective=")

    // Opt-out via DISP_OPT_OBJECTIVE=none
    const envOff = spawnSync(
      process.execPath,
      [tsxCli, runTs, `--opt-store=${storeDir}`, srcFile],
      { encoding: "utf-8", env: { ...baseEnv, DISP_OPT_OBJECTIVE: "none" } },
    )
    expect(envOff.status, envOff.stderr).toBe(0)
    expect(envOff.stderr).not.toContain("[opt] objective=")
  }, 30_000)

  it("emits a 1-line stderr hint when a watched hot engine misses an empty store", () => {
    const dir = makeTempDir()
    const emptyStore = join(dir, "empty-store")
    const srcFile = join(dir, "seed_miss.disp")
    writeFileSync(srcFile, `seed_engine := {x} => x\ntest seed_engine(t) = t\n`)

    // Unit check on createOptInstaller
    const s = wasmEvalBackend.createSession()
    try {
      const inst = createOptInstaller(s as unknown as Session<Tree>, {
        objective: "x86-latency",
        storeDir: emptyStore,
        requireExisting: true,
        warnMissingHot: true,
      })
      expect(inst).not.toBeNull()
      inst!.onParseItem({
        kind: "let",
        name: "t05_engine",
        depth: 0,
        tree: s.leaf() as unknown as Tree,
        stats: { steps: 0, calls: 0, uniqueNodes: 0, memoWrites: 0, kRules: 0, sRules: 0, triageLeafRules: 0, triageStemRules: 0, triageForkRules: 0, treeEqRules: 0 },
      })
      expect(inst!.missedWatched).toEqual(["t05_engine"])
    } finally {
      s.dispose()
    }

    // End-to-end CLI check
    const r = spawnSync(
      process.execPath,
      [resolve("node_modules/tsx/dist/cli.mjs"), resolve("src/run.ts"), `--opt-store=${emptyStore}`, srcFile],
      { encoding: "utf-8", env: { ...process.env, CI: "", DISP_MEMO_CACHE: "0", DISP_OPT_OBJECTIVE: "" } },
    )
    expect(r.status, r.stderr).toBe(0)
    expect(r.stderr).toContain("[opt] hint: no cached JIT view matched seed_engine")
    expect(r.stderr).toContain("npm run opt:build")
  }, 30_000)

  it("scripts/build-wasm.ts certifies by default and allows opt-out with --no-certify", () => {
    const dir = makeTempDir()
    const srcFile = resolve("lib/frontend/cir.disp")

    const tsxCli = resolve("node_modules/tsx/dist/cli.mjs")
    const buildWasm = resolve("scripts/build-wasm.ts")

    // Default: certifies without passing --certify (using --skip-universal to keep test fast)
    const certStore = join(dir, "cert-store")
    const certRun = spawnSync(
      process.execPath,
      [tsxCli, buildWasm, srcFile, "--raw", "--fn=cir_lit", "--skip-universal", `--store=${certStore}`],
      { encoding: "utf-8", env: { ...process.env, DISP_MEMO_CACHE: "0" } },
    )
    expect(certRun.status, certRun.stderr).toBe(0)
    expect(certRun.stdout).toContain("passes=certify")
    expect(certRun.stdout).toContain("[kernel-certified")

    // Opt-out: --no-certify emits uncertified view
    const rawStore = join(dir, "raw-store")
    const noCertRun = spawnSync(
      process.execPath,
      [tsxCli, buildWasm, srcFile, "--raw", "--fn=cir_lit", "--no-certify", `--store=${rawStore}`],
      { encoding: "utf-8", env: { ...process.env, DISP_MEMO_CACHE: "0" } },
    )
    expect(noCertRun.status, noCertRun.stderr).toBe(0)
    expect(noCertRun.stdout).toContain("passes=base")
    expect(noCertRun.stdout).not.toContain("[kernel-certified")
  }, 60_000)
})
