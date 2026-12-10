// Stage 1 End-to-End Tests: Disp-Native Direct-to-x86 Meta-Optimizer over `lib/io.disp`
// (`lib/flywheel/meta_driver.disp` + `scripts/meta-opt-x86.ts`).
//
// Proves all 4 Stage 1 deliverables on real x86-64 silicon (zero Cranelift/Wasm codegen):
//   1. Local FO tactics + calibrated OOO sim pre-filtering + real silicon `IO.bench_x86_tree`
//      + `Fo.verify_opt_mod` certification + `Score.total` + live `IO.install_x86` hot-swap.
//   2. Direct Disp -> `IO.exec` (LLM) -> CEGIS counterexample retry -> Disp parse -> x86-64 compile
//      -> silicon parity & speedup -> atomic `FS.write_file` + `FS.rename` receipt persistence,
//      plus strict certification guard (`requireCert: true`).
//   3. Deterministic `RecordingIoHost` -> JSON -> `ReplayIoHost` replay (zero real LLM calls on replay).
//   4. Profile-guided target prioritization (`IO.read_profile` + `recordProfileTraces`) +
//      multi-round continuous loop (`rounds: 2`).

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { encodeStr, loadNativeFrontend } from "../src/frontend/native_driver.js"
import {
  CapabilityGuardedHost,
  DEFAULT_STDIO_CAPS,
  MemoryIoHost,
  RecordingIoHost,
  ReplayIoHost,
  type IoTraceEntry,
} from "../src/io/index.js"
import { createNodeIoHost } from "../src/io/node.js"
import { mergeProfileSnapshot, recordProfileTraces } from "../src/opt/profile-cache.js"
import { createX86Compiler, loadX86CertHarness, type X86NativeCompiler } from "../src/x86/backend.js"
import { runDispMetaOptimizer } from "../scripts/meta-opt-x86.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

function x86NativeAvailable(): boolean {
  if (!wasmEvalAvailable()) return false
  const s = wasmEvalBackend.createSession()
  try {
    return Boolean(s.x86Supported?.())
  } finally {
    s.dispose()
  }
}

describe.skipIf(!x86NativeAvailable())("Stage 1: Disp-Native Direct-to-x86 Meta-Optimizer over IO", () => {
  let compiler: X86NativeCompiler

  beforeAll(() => {
    compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT })
  }, 180_000)

  afterAll(() => {
    compiler?.dispose()
  })

  it("1. local x86 tactics + OOO sim + silicon IO.bench_x86_tree + Fo.verify_opt_mod + live IO.install_x86 hot-swap", async () => {
    const dir = mkdtempSync("/tmp/disp-stage1-local-")
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)
      const host = createNodeIoHost(
        {
          ...DEFAULT_STDIO_CAPS,
          fs: { readRoots: [ROOT, dir], writeRoots: [dir] },
        },
        { cwd: ROOT },
      )

      const res = await runDispMetaOptimizer({
        targets: [
          {
            filePath: "lib/raw_util.disp",
            fnName: "raw_rev",
            raw: true,
            weight: 2,
            makeSamples: sess => {
              const ss = sess as unknown as Session<Tree>
              return [
                [encodeStr(ss, "") as unknown as number],
                [encodeStr(ss, "disp-stage1-direct-x86") as unknown as number],
              ]
            },
          },
        ],
        rounds: 1,
        stateDir: dir,
        simTopK: 2,
        requireCert: true,
        installLive: true,
        session: ws,
        compiler,
        frontend: fe,
        certHarness: harness,
        host,
        repoRoot: ROOT,
      })

      expect(res.rounds.length).toBe(1)
      const r0 = res.rounds[0]!
      expect(r0.metaScore).not.toBeNull()
      expect(r0.metaScore!).toBeGreaterThan(0)
      expect(r0.installedCount).toBe(1)
      expect(r0.targets.length).toBe(1)

      const t = r0.targets[0]!
      expect(t.name).toBe("raw_rev")
      expect(t.certified).toBe(true)
      expect(t.installed).toBe(true)
      expect(t.winBytes).toBeGreaterThan(0)
      expect(t.winCycles).toBeGreaterThan(0n)
      expect(t.score).not.toBeNull()

      // Verify atomic receipt was written via FS.write_file + FS.rename
      const receipt = readFileSync(join(dir, "raw_rev.meta"), "utf8")
      expect(receipt).toContain("target=raw_rev")
      expect(receipt).toContain("cert=kernel-certified")
      expect(receipt).toContain("installed=true")

      // Verify live `IO.install_x86` morphism actually fires when calling `raw_rev` in `ws`!
      const rawRevH = res.targetHandles.get("raw_rev")!
      const hitsBefore = ws.wasmCounters().morphismHits
      const outH = ws.apply(rawRevH, encodeStr(s, "hello-x86") as unknown as number)
      const hitsAfter = ws.wasmCounters().morphismHits
      expect(hitsAfter).toBeGreaterThan(hitsBefore)
      expect(ws.equal!(outH, encodeStr(s, "68x-olleh") as unknown as number)).toBe(true)
    } finally {
      ws.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)

  it("2. Disp -> IO.exec (LLM) -> CEGIS retry -> direct x86 compile -> silicon speedup + strict-cert guard + replay", async () => {
    const dir = mkdtempSync("/tmp/disp-stage1-llm-")
    const slowFile = join(dir, "slow_rev.disp")
    // Quadratic O(n^2) list reverse using repeated right-append
    writeFileSync(
      slowFile,
      [
        `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
        `raw open use raw "${join(ROOT, "lib/list.disp")}"`,
        `raw let rec slow_app := {xs, ys} => if (xs.is_nil) { ys } else { cons(xs.head, slow_app(xs.tail, ys)) }`,
        `raw rec slow_rev := {xs} => if (xs.is_nil) { [] } else { slow_app(slow_rev(xs.tail), [xs.head]) }`,
      ].join("\n") + "\n",
      "utf8",
    )

    const ws1 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s1 = ws1 as unknown as Session<Tree>
    let recordedTrace: IoTraceEntry[] = []
    let llmPrompts: string[] = []

    try {
      const fe = loadNativeFrontend(s1, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws1, ROOT)

      // Mock LLM behind `IO.exec("mock-llm", ...)`:
      //   Call 1: returns a BUGGY implementation (identity) -> Disp catches mismatch on x86 silicon!
      //   Call 2: receives the CEGIS failure message from Disp and returns O(n) tail-recursive accumulator!
      const mem = new MemoryIoHost({
        cwd: dir,
        execHandler: (_cmd, _args, stdin) => {
          llmPrompts.push(stdin)
          if (llmPrompts.length === 1) {
            return {
              exitCode: 0,
              stdout: "```disp\nraw slow_rev := {xs} => xs\n```\n",
              stderr: "",
            }
          }
          return {
            exitCode: 0,
            stdout: [
              "Here is an O(n) tail-recursive implementation:",
              "```disp",
              "raw let rec rev_acc := {xs, acc} => if (xs.is_nil) { acc } else { rev_acc(xs.tail, cons(xs.head, acc)) }",
              "raw slow_rev := {xs} => rev_acc(xs, [])",
              "```",
            ].join("\n"),
            stderr: "",
          }
        },
      })
      const guarded = new CapabilityGuardedHost(mem, {
        ...DEFAULT_STDIO_CAPS,
        fs: { allowAllRead: true, allowAllWrite: true },
        proc: { allowCommands: ["mock-llm"] },
      })
      const rec = new RecordingIoHost(guarded)

      const makeSamples = (sess: WasmEvalSession) => {
        const ss = sess as unknown as Session<Tree>
        return [
          [encodeStr(ss, "abcd") as unknown as number],
          [encodeStr(ss, "0123456789abcdefghijklmnopqrstuvwxyz0123456789") as unknown as number],
        ]
      }

      const res = await runDispMetaOptimizer({
        targets: [{ filePath: slowFile, fnName: "slow_rev", raw: true, weight: 3, makeSamples }],
        rounds: 1,
        stateDir: "/state",
        llmCmd: "mock-llm",
        llmArgs: ["--model", "test"],
        maxLlmRounds: 2,
        simTopK: 2,
        requireCert: false,
        installLive: true,
        targetSpeedupPct: 125,
        session: ws1,
        compiler,
        frontend: fe,
        certHarness: harness,
        host: rec,
        repoRoot: ROOT,
      })

      expect(llmPrompts.length).toBe(2)
      // Round 2 prompt MUST carry the exact CEGIS counterexample feedback generated by Disp!
      expect(llmPrompts[1]).toContain("output mismatch on sample #0")

      const t = res.rounds[0]!.targets[0]!
      expect(t.winner).toBe("llm_r2+x86_opt")
      expect(t.llmCalls).toBe(2)
      expect(t.ceCount).toBeGreaterThanOrEqual(1)
      expect(t.winCycles).toBeLessThan(t.baseCycles)
      expect(t.installed).toBe(true)

      // Confirm atomic receipt exists in MemoryIoHost and temp file was renamed away
      const receipt = await mem.readFile("/state/slow_rev.meta")
      expect(receipt).toContain("winner=llm_r2+x86_opt")
      expect(await mem.exists("/state/slow_rev.meta.tmp")).toBe(false)

      // Confirm live installed x86 view computes the exact reverse!
      const slowRevH = res.targetHandles.get("slow_rev")!
      const revOut = ws1.apply(slowRevH, encodeStr(s1, "disp-cegis-ok") as unknown as number)
      expect(ws1.equal!(revOut, encodeStr(s1, "ko-sigec-psid") as unknown as number)).toBe(true)

      // Save trace and replay the ENTIRE run deterministically with ZERO real LLM calls!
      recordedTrace = JSON.parse(JSON.stringify(rec.trace)) as IoTraceEntry[]
      const ws2 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
      try {
        const s2 = ws2 as unknown as Session<Tree>
        const fe2 = loadNativeFrontend(s2, { accelerateWasm: false, accelerateX86: true })
        const harness2 = loadX86CertHarness(ws2, ROOT)
        const replay = new ReplayIoHost(recordedTrace)
        const replayRes = await runDispMetaOptimizer({
          targets: [{ filePath: slowFile, fnName: "slow_rev", raw: true, weight: 3, makeSamples }],
          rounds: 1,
          stateDir: "/state",
          llmCmd: "mock-llm",
          llmArgs: ["--model", "test"],
          maxLlmRounds: 2,
          simTopK: 2,
          requireCert: false,
          installLive: true,
          targetSpeedupPct: 125,
          session: ws2,
          compiler,
          frontend: fe2,
          certHarness: harness2,
          host: replay,
          repoRoot: ROOT,
        })
        expect(replayRes.rounds[0]!.targets[0]!.winner).toBe("llm_r2+x86_opt")
        expect(replay.remaining).toBe(0)
      } finally {
        ws2.dispose()
      }

      // Strict certification check (`requireCert: true`): uncertified multi-fn LLM rewrite is rejected
      // and the certified baseline/local incumbent stays protected!
      const ws3 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
      try {
        const s3 = ws3 as unknown as Session<Tree>
        const fe3 = loadNativeFrontend(s3, { accelerateWasm: false, accelerateX86: true })
        const harness3 = loadX86CertHarness(ws3, ROOT)
        let strictCalls = 0
        const strictHost = new CapabilityGuardedHost(
          new MemoryIoHost({
            cwd: dir,
            execHandler: () => {
              strictCalls++
              return {
                exitCode: 0,
                stdout: "```disp\nraw let rec rev_acc := {xs, acc} => if (xs.is_nil) { acc } else { rev_acc(xs.tail, cons(xs.head, acc)) }\nraw slow_rev := {xs} => rev_acc(xs, [])\n```\n",
                stderr: "",
              }
            },
          }),
          {
            ...DEFAULT_STDIO_CAPS,
            fs: { allowAllRead: true, allowAllWrite: true },
            proc: { allowCommands: ["mock-llm"] },
          },
        )
        const strictRes = await runDispMetaOptimizer({
          targets: [{ filePath: slowFile, fnName: "slow_rev", raw: true, weight: 1, makeSamples }],
          rounds: 1,
          stateDir: "/strict",
          llmCmd: "mock-llm",
          maxLlmRounds: 1,
          simTopK: 2,
          requireCert: true,
          installLive: false,
          targetSpeedupPct: 200,
          session: ws3,
          compiler,
          frontend: fe3,
          certHarness: harness3,
          host: strictHost,
          repoRoot: ROOT,
        })
        expect(strictCalls).toBe(1)
        const st = strictRes.rounds[0]!.targets[0]!
        expect(st.certified).toBe(true)
        expect(st.winner).not.toContain("llm_")
      } finally {
        ws3.dispose()
      }
    } finally {
      ws1.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)

  it("3. profile-driven priority ordering (IO.read_profile + trace capture) & multi-round continuous loop", async () => {
    const dir = mkdtempSync("/tmp/disp-stage1-prof-")
    const profilePath = join(dir, "profiles.json")
    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    try {
      // Seed profile cache: `raw_len` is MUCH hotter than `raw_rev`, and has a captured concrete trace!
      mergeProfileSnapshot(
        "stage1-bench",
        new Map([
          ["raw_rev", { calls: 10, inclusiveSteps: 500, sourcePath: "lib/raw_util.disp" }],
          ["raw_len", { calls: 400, inclusiveSteps: 80_000, sourcePath: "lib/raw_util.disp" }],
        ]),
        profilePath,
      )
      const traceArg = s.dumpTernary(encodeStr(s, "captured-trace-from-runtime"))
      recordProfileTraces("raw_len", [[traceArg]], { path: profilePath })

      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)
      const host = new CapabilityGuardedHost(
        new MemoryIoHost({ cwd: dir }),
        { ...DEFAULT_STDIO_CAPS, fs: { allowAllRead: true, allowAllWrite: true } },
      )

      // Deliberately pass `raw_rev` BEFORE `raw_len` — `IO.read_profile` must reorder `raw_len` first!
      const res = await runDispMetaOptimizer({
        targets: [
          {
            filePath: "lib/raw_util.disp",
            fnName: "raw_rev",
            raw: true,
            weight: 1,
            makeSamples: sess => [[encodeStr(sess as unknown as Session<Tree>, "abc") as unknown as number]],
          },
          {
            filePath: "lib/raw_util.disp",
            fnName: "raw_len",
            raw: true,
            weight: 1,
            makeSamples: sess => [[encodeStr(sess as unknown as Session<Tree>, "abcd") as unknown as number]],
          },
        ],
        rounds: 2,
        stateDir: "/meta",
        simTopK: 2,
        requireCert: true,
        installLive: true,
        profilePath,
        session: ws,
        compiler,
        frontend: fe,
        certHarness: harness,
        host,
        repoRoot: ROOT,
      })

      expect(res.rounds.length).toBe(2)
      for (let r = 0; r < 2; r++) {
        const rr = res.rounds[r]!
        expect(rr.round).toBe(r)
        expect(rr.metaScore).not.toBeNull()
        expect(rr.targets.map(t => t.name)).toEqual(["raw_len", "raw_rev"])
        expect(rr.targets.every(t => t.certified && t.installed)).toBe(true)
      }
    } finally {
      ws.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)
})
