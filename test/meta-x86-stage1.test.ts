// Stage 1 End-to-End Tests: Disp-Native Direct-to-x86 Meta-Optimizer over `lib/io.disp`
// (`lib/flywheel/meta_driver.disp` + `scripts/meta-opt-x86.ts`).
//
// Proves every Stage 1 invariant on real x86-64 silicon (zero Cranelift/Wasm codegen):
//   1. Honest structural baseline verification + real `Fo.verify_opt_mod` certification on non-base
//      local tactics (`[pair(0,0), ...]`) + OOO sim + silicon `IO.bench_x86_tree` + live 5-arg
//      `IO.install_x86` hot-swap + atomic `FS.write_file` + `FS.rename` receipt persistence.
//   2. Direct Disp -> `IO.exec` (LLM) -> rich CEGIS counterexample feedback (`args`, `expected`, `got`)
//      -> direct x86 compile -> silicon speedup -> stateful Round 1 ratchet (`llmCalls === 0`)
//      -> 100% offline deterministic `ReplayIoHost` replay + `requireCert: true` strict guard.
//   3. End-to-end `src/run.ts --record-profile` capturing real call/step counts AND concrete argument
//      `traces` from `test` calls -> `IO.read_profile` priority ordering -> offline `ReplayIoHost`
//      replay even after deleting `profiles.json` on disk.
//   4. Stateful multi-round self-healing rollback: newly observed profile trace in Round 1 falsifies
//      an earlier uncertified Round 0 incumbent, demotes it, and drives Round 1 CEGIS to the true fix.

import { describe, it, expect, beforeAll, afterAll } from "vitest"
import { tmpdir } from "node:os"
import { execFileSync } from "node:child_process"
import { mkdtempSync, readFileSync, rmSync, unlinkSync, writeFileSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { encodeList, encodeNat, encodeStr, loadNativeFrontend, runNativeFile } from "../src/frontend/native_driver.js"
import {
  CapabilityGuardedHost,
  DEFAULT_STDIO_CAPS,
  MemoryIoHost,
  RecordingIoHost,
  ReplayIoHost,
  type IoTraceEntry,
} from "../src/io/index.js"
import { createNodeIoHost } from "../src/io/node.js"
import { loadProfileCache, mergeProfileSnapshot, recordProfileTraces } from "../src/opt/profile-cache.js"
import { createX86Compiler, loadX86CertHarness, type X86NativeCompiler } from "../src/x86/backend.js"
import { extractTargetSourceSlice, runDispMetaOptimizer } from "../scripts/meta-opt-x86.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

function writeSlowReverse(dir: string): string {
  const slowFile = join(dir, "slow_rev.disp")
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
  return slowFile
}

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

  it("1. structural base cert + real Fo.verify_opt_mod on non-base tactic + silicon race + live IO.install_x86", async () => {
    const dir = mkdtempSync("/tmp/disp-stage1-local-")
    const modFile = join(dir, "rev_wrap.disp")
    // Wrapper with a dead pure `let` + helper call so raw FO_IR differs from `opt` / `inline+opt`
    // and `Fo.verify_opt_mod(raw, opt, [pair(0,0), ...])` genuinely returns `true`!
    writeFileSync(
      modFile,
      [
        `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
        `raw open use raw "${join(ROOT, "lib/list.disp")}"`,
        `raw let rec rev_go := {xs, acc} => if (xs.is_nil) { acc } else { rev_go(xs.tail, cons(xs.head, acc)) }`,
        `raw rev_wrap := {xs} => {`,
        `  let dead1 := pair(xs, xs)`,
        `  let dead2 := pair(dead1, dead1)`,
        `  let y := xs`,
        `  rev_go(y, [])`,
        `}`,
      ].join("\n") + "\n",
      "utf8",
    )

    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    try {
      // Also sanity-check targeted source slicing on a large stdlib file
      const rawUtilSrc = readFileSync(join(ROOT, "lib/raw_util.disp"), "utf8")
      const slice = extractTargetSourceSlice(rawUtilSrc, "raw_nat_to_str")
      expect(slice).toContain("raw_nat_to_str")

      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)
      const host = createNodeIoHost(
        {
          ...DEFAULT_STDIO_CAPS,
          fs: { readRoots: [ROOT, dir], writeRoots: [dir] },
        },
        { cwd: ROOT },
      )

      // Prove `Fo.verify_opt_mod` directly returns `true` on `opt` / `inline+opt` with our fixed `[pair(i, i)]` remap
      const res = await runDispMetaOptimizer({
        targets: [
          {
            filePath: modFile,
            fnName: "rev_wrap",
            raw: true,
            weight: 2,
            useRawBaseline: true,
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
        simTopK: 0, // race all compiled local candidates so `opt` & `base` both compete on silicon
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

      const t = r0.targets[0]!
      expect(t.name).toBe("rev_wrap")
      expect(t.certified).toBe(true)
      expect(t.installed).toBe(true)
      expect(t.winBytes).toBeGreaterThan(0)
      expect(t.winCycles).toBeGreaterThan(0n)
      expect(t.score).not.toBeNull()

      // Directly assert `Fo.verify_opt_mod` certified the non-base `"opt"` FO_IR (not just `"base"`)!
      const modRes = runNativeFile(fe, modFile, { raw: true })
      const ext = compiler.extractFromModArt(ws, modRes.art as unknown as number, "rev_wrap")
      expect(ext.ok).toBe(true)
      if (ext.ok) {
        expect(ws.equal!(ext.rawFoModH, ext.optFoModH)).toBe(false)
        const idRemap = encodeList(s, [
          s.fork(encodeNat(s, 0), encodeNat(s, 0)),
          s.fork(encodeNat(s, 1), encodeNat(s, 1)),
        ]) as unknown as number
        let vo = ws.apply(harness.verifyOptModFn, ext.rawFoModH)
        vo = ws.apply(vo, ext.optFoModH)
        vo = ws.apply(vo, idRemap)
        expect(ws.classify!(vo).tag).toBe("leaf") // `true`!
      }

      // Verify atomic receipt was written via FS.write_file + FS.rename
      const receipt = readFileSync(join(dir, "rev_wrap.meta"), "utf8")
      expect(receipt).toContain("target=rev_wrap")
      expect(receipt).toContain("cert=kernel-certified")
      expect(receipt).toContain("installed=true")

      // Verify live 5-arg `IO.install_x86` morphism fires when calling `rev_wrap` in `ws`
      const revWrapH = res.targetHandles.get("rev_wrap")!
      const hitsBefore = ws.wasmCounters().morphismHits
      const outH = ws.apply(revWrapH, encodeStr(s, "hello-x86") as unknown as number)
      const hitsAfter = ws.wasmCounters().morphismHits
      expect(hitsAfter).toBeGreaterThan(hitsBefore)
      expect(ws.equal!(outH, encodeStr(s, "68x-olleh") as unknown as number)).toBe(true)
    } finally {
      ws.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)

  it("finds and installs a checked accumulator without model calls", async () => {
    const dir = mkdtempSync(join(tmpdir(), "disp-accumulate-"))
    const slowFile = writeSlowReverse(dir)

    const ws = wasmEvalBackend.createSession()
    const s = ws as unknown as Session<Tree>
    const host = new MemoryIoHost()
    try {
      const res = await runDispMetaOptimizer({
        targets: [{
          filePath: slowFile, fnName: "slow_rev", raw: true, weight: 1,
          makeSamples: () => [[encodeStr(s, "abcdefghijklmnopqrstuvwxyz".repeat(4)) as unknown as number]],
        }],
        rounds: 1,
        stateDir: "/state",
        maxLlmRounds: 0,
        simTopK: 1,
        requireCert: true,
        installLive: true,
        session: ws,
        compiler,
        host,
        repoRoot: ROOT,
      })
      const result = res.rounds[0]!.targets[0]!
      expect(result.llmCalls).toBe(0)
      expect(result.winner).toMatch(/^accumulate-reverse\+x86_/)
      expect(result.certified).toBe(true)
      expect(result.installed).toBe(true)
      expect(result.winCycles).toBeLessThan(result.baseCycles)
      expect(await host.exists("/state/slow_rev.meta")).toBe(true)
      const reversed = ws.apply(res.targetHandles.get("slow_rev")!, encodeStr(s, "drawer") as unknown as number)
      expect(ws.equal!(reversed, encodeStr(s, "reward") as unknown as number)).toBe(true)
    } finally {
      ws.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)

  it("2. Disp -> IO.exec (LLM) -> rich CEGIS feedback -> stateful Round 1 ratchet -> offline replay + strict guard", async () => {
    const dir = mkdtempSync("/tmp/disp-stage1-llm-")
    const slowFile = writeSlowReverse(dir)

    const ws1 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s1 = ws1 as unknown as Session<Tree>
    const llmPrompts: string[] = []

    try {
      const fe = loadNativeFrontend(s1, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws1, ROOT)

      // Call 1: buggy identity -> Disp prints exact failing args/expected/got into Call 2 prompt!
      // Call 2: O(n) tail-recursive accumulator -> wins Round 0 AND carries into Round 1 with ZERO extra LLM calls!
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
              "O(n) tail-recursive implementation:",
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
        rounds: 2,
        stateDir: "/state",
        llmCmd: "mock-llm",
        llmArgs: ["--model", "test"],
        maxLlmRounds: 2,
        simTopK: 2,
        requireCert: false,
        installLive: true,
        targetSpeedupPct: 300,
        session: ws1,
        compiler,
        frontend: fe,
        certHarness: harness,
        host: rec,
        repoRoot: ROOT,
      })

      expect(res.rounds.length).toBe(2)
      // Total LLM calls across BOTH rounds MUST be 2 (Round 0 = 2, Round 1 = 0 because incumbent ratcheted!)
      expect(llmPrompts.length).toBe(2)
      expect(llmPrompts[1]).toContain('args=["abcd"]')
      expect(llmPrompts[1]).toContain('expected="dcba"')
      expect(llmPrompts[1]).toContain('got="abcd"')

      const r0 = res.rounds[0]!.targets[0]!
      const r1 = res.rounds[1]!.targets[0]!
      // The second proposal races three emitters. Recover the winner from the measured cycles.
      const proposal = rec.trace.filter(e => e.op === "Proc/exec")[1]!
      const saved = rec.trace.find(e => e.op === "FS/write_file" &&
        (e.arg as { path: string }).path === "/state/slow_rev.meta.tmp")!
      const cycles = rec.trace
        .filter(e => proposal.seq < e.seq && e.seq < saved.seq && e.op === "Runtime/timing" && e.arg === "bench_x86_tree")
        .map(e => BigInt(String(e.response)))
      const emitters = ["opt", "raw", "memo"]
      const samples = makeSamples(ws1).length
      expect(cycles).toHaveLength(emitters.length * 3 * samples)
      const scores = emitters.map((name, i) => {
        const totals = [0, 1, 2].map(trial => {
          const offset = (3 * i + trial) * samples
          return cycles.slice(offset, offset + samples).reduce((sum, n) => sum + n, 0n)
        })
        return { name, median: totals.sort((a, b) => Number(a - b))[1]! }
      })
      const best = scores.reduce((a, b) => a.median <= b.median ? a : b)
      expect(r0.winner).toBe(`llm_r2+x86_${best.name}`)
      expect(r0.winCycles).toBe(best.median)
      expect(r0.certified).toBe(true)
      expect(r0.llmCalls).toBe(2)
      expect(r0.ceCount).toBeGreaterThanOrEqual(1)
      expect(r0.winCycles).toBeLessThan(r0.baseCycles)
      expect(r0.installed).toBe(true)

      // Stateful Round 1 kept the fast O(n) winner without re-calling the LLM; `fw_verify_alg_equiv` certifies `slow_rev -> rev_acc`!
      expect(r1.llmCalls).toBe(0)
      expect(r1.certified).toBe(true)
      expect(r1.winCycles).toBeLessThan(r1.baseCycles)
      expect(r1.installed).toBe(true)

      const receipt = await mem.readFile("/state/slow_rev.meta")
      expect(receipt).toContain("installed=true")
      expect(await mem.exists("/state/slow_rev.meta.tmp")).toBe(false)

      const slowRevH = res.targetHandles.get("slow_rev")!
      const revOut = ws1.apply(slowRevH, encodeStr(s1, "disp-cegis-ok") as unknown as number)
      expect(ws1.equal!(revOut, encodeStr(s1, "ko-sigec-psid") as unknown as number)).toBe(true)

      // Replay ALL 2 rounds deterministically offline (including recorded `Runtime/read_profile` + `Runtime/timing`)!
      const recordedTrace = JSON.parse(JSON.stringify(rec.trace)) as IoTraceEntry[]
      expect(recordedTrace.some(e => e.op === "Runtime/read_profile")).toBe(true)
      expect(recordedTrace.some(e => e.op === "Runtime/timing")).toBe(true)
      const ws2 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
      try {
        const s2 = ws2 as unknown as Session<Tree>
        const fe2 = loadNativeFrontend(s2, { accelerateWasm: false, accelerateX86: true })
        const harness2 = loadX86CertHarness(ws2, ROOT)
        const replay = new ReplayIoHost(recordedTrace)
        const replayRes = await runDispMetaOptimizer({
          targets: [{ filePath: slowFile, fnName: "slow_rev", raw: true, weight: 3, makeSamples }],
          rounds: 2,
          stateDir: "/state",
          llmCmd: "mock-llm",
          llmArgs: ["--model", "test"],
          maxLlmRounds: 2,
          simTopK: 2,
          requireCert: false,
          installLive: true,
          targetSpeedupPct: 300,
          session: ws2,
          compiler,
          frontend: fe2,
          certHarness: harness2,
          host: replay,
          repoRoot: ROOT,
        })
        expect(replayRes.rounds).toEqual(res.rounds)
        expect(replay.remaining).toBe(0)
      } finally {
        ws2.dispose()
      }

      // Strict certification guard:
      //  (a) Sound algorithmic rewrite (`slow_rev -> rev_acc`) IS certified by `fw_verify_alg_equiv` under `requireCert: true`!
      //  (b) Uncertified sample-overfitting / sneaky rewrite IS strictly rejected under `requireCert: true`!
      const ws3 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
      try {
        const s3 = ws3 as unknown as Session<Tree>
        const fe3 = loadNativeFrontend(s3, { accelerateWasm: false, accelerateX86: true })
        const harness3 = loadX86CertHarness(ws3, ROOT)
        let certCalls = 0
        const soundHost = new CapabilityGuardedHost(
          new MemoryIoHost({
            cwd: dir,
            execHandler: () => {
              certCalls++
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
        const soundRes = await runDispMetaOptimizer({
          targets: [{ filePath: slowFile, fnName: "slow_rev", raw: true, weight: 1, makeSamples }],
          rounds: 1,
          stateDir: "/strict-sound",
          llmCmd: "mock-llm",
          maxLlmRounds: 1,
          simTopK: 2,
          requireCert: true,
          installLive: false,
          targetSpeedupPct: 300,
          session: ws3,
          compiler,
          frontend: fe3,
          certHarness: harness3,
          host: soundHost,
          repoRoot: ROOT,
        })
        expect(certCalls).toBe(1)
        const stSound = soundRes.rounds[0]!.targets[0]!
        expect(stSound.certified).toBe(true)
        expect(stSound.winner).toMatch(/^llm_r1\+x86_(opt|raw|memo)$/)
        expect(stSound.winCycles).toBeLessThan(stSound.baseCycles)

        // Sneaky sample-overfitting rewrite (matches both samples via branch, fails inductive proof) MUST be rejected!
        let sneakyCalls = 0
        const sneakyHost = new CapabilityGuardedHost(
          new MemoryIoHost({
            cwd: dir,
            execHandler: () => {
              sneakyCalls++
              return {
                exitCode: 0,
                stdout: [
                  "```disp",
                  "raw let rec rev_acc := {xs, acc} => if (xs.is_nil) { acc } else { rev_acc(xs.tail, cons(xs.head, acc)) }",
                  "raw slow_rev := {xs} => if (xs == \"abcd\") { \"dcba\" } else { rev_acc(xs, []) }",
                  "```",
                ].join("\n") + "\n",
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
          stateDir: "/strict-sneaky",
          llmCmd: "mock-llm",
          maxLlmRounds: 1,
          simTopK: 2,
          requireCert: true,
          installLive: false,
          targetSpeedupPct: 300,
          session: ws3,
          compiler,
          frontend: fe3,
          certHarness: harness3,
          host: sneakyHost,
          repoRoot: ROOT,
        })
        expect(sneakyCalls).toBe(1)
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

  it("3. real run.ts --record-profile captures counts + traces -> IO.read_profile ordering -> offline replay after deleting profiles.json", async () => {
    const dir = mkdtempSync("/tmp/disp-stage1-prof-")
    const profilePath = join(dir, "profiles.json")
    const workloadFile = join(dir, "workload.disp")
    writeFileSync(
      workloadFile,
      [
        `raw open use raw "${join(ROOT, "lib/prelude.disp")}"`,
        `raw open use raw "${join(ROOT, "lib/raw_util.disp")}"`,
        `test raw_len("captured-from-run-ts-1") = 22`,
        `test raw_len("captured-from-run-ts-22") = 23`,
        `test raw_rev("abc") = "cba"`,
      ].join("\n") + "\n",
      "utf8",
    )

    // 1. Actually invoke `src/run.ts --record-profile=<profilePath>` to capture real counts + test traces!
    execFileSync(
      process.execPath,
      [join(ROOT, "node_modules/.bin/tsx"), join(ROOT, "src/run.ts"), `--record-profile=${profilePath}`, workloadFile],
      { cwd: ROOT, stdio: "pipe", timeout: 60_000 },
    )
    const captured = loadProfileCache(profilePath)
    expect(captured.defs.raw_len?.sourcePath).toBe("lib/raw_util.disp")
    expect(captured.defs.raw_len?.inclusiveSteps ?? 0).toBeGreaterThan(0)
    expect(captured.defs.raw_rev?.sourcePath).toBe("lib/raw_util.disp")
    expect(captured.traces?.raw_len?.length ?? 0).toBeGreaterThanOrEqual(2)
    expect(captured.traces?.raw_rev?.length ?? 0).toBeGreaterThanOrEqual(1)

    // Boost `raw_len` call count so priority ordering (`raw_len` before `raw_rev`) is unambiguous,
    // and add a wrong-arity trace tuple to verify Disp's arity filter skips it safely!
    mergeProfileSnapshot(
      "stage1-boost",
      new Map([
        ["raw_rev", { calls: 10, inclusiveSteps: 500, sourcePath: "lib/raw_util.disp" }],
        ["raw_len", { calls: 500, inclusiveSteps: 90_000, sourcePath: "lib/raw_util.disp" }],
      ]),
      profilePath,
    )
    recordProfileTraces("raw_len", [["0", "0"]], { path: profilePath }) // arity 2 != arity 1 -> must be filtered!

    const ws1 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s1 = ws1 as unknown as Session<Tree>
    try {
      const fe = loadNativeFrontend(s1, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws1, ROOT)
      const rec = new RecordingIoHost(
        createNodeIoHost(
          { ...DEFAULT_STDIO_CAPS, fs: { readRoots: [ROOT, dir], writeRoots: [dir] } },
          { cwd: ROOT, profilePath },
        ),
      )

      const targetSpecs = [
        {
          filePath: "lib/raw_util.disp",
          fnName: "raw_rev",
          raw: true,
          weight: 1,
          makeSamples: (sess: WasmEvalSession) => [[encodeStr(sess as unknown as Session<Tree>, "abc") as unknown as number]],
        },
        {
          filePath: "lib/raw_util.disp",
          fnName: "raw_len",
          raw: true,
          weight: 1,
          makeSamples: (sess: WasmEvalSession) => [[encodeStr(sess as unknown as Session<Tree>, "abcd") as unknown as number]],
        },
      ]

      const res = await runDispMetaOptimizer({
        targets: targetSpecs,
        rounds: 2,
        stateDir: dir,
        simTopK: 2,
        requireCert: true,
        installLive: true,
        session: ws1,
        compiler,
        frontend: fe,
        certHarness: harness,
        host: rec,
        repoRoot: ROOT,
      })

      expect(res.rounds.length).toBe(2)
      for (let r = 0; r < 2; r++) {
        const rr = res.rounds[r]!
        expect(rr.targets.map(t => t.name)).toEqual(["raw_len", "raw_rev"])
        expect(rr.targets.every(t => t.certified && t.installed)).toBe(true)
      }

      // 2. Delete `profiles.json` on disk and prove `ReplayIoHost` still replays bit-for-bit offline!
      unlinkSync(profilePath)
      const ws2 = wasmEvalBackend.createSession() as unknown as WasmEvalSession
      try {
        const s2 = ws2 as unknown as Session<Tree>
        const fe2 = loadNativeFrontend(s2, { accelerateWasm: false, accelerateX86: true })
        const harness2 = loadX86CertHarness(ws2, ROOT)
        const replay = new ReplayIoHost(JSON.parse(JSON.stringify(rec.trace)) as IoTraceEntry[])
        const repRes = await runDispMetaOptimizer({
          targets: targetSpecs,
          rounds: 2,
          stateDir: dir,
          simTopK: 2,
          requireCert: true,
          installLive: true,
          session: ws2,
          compiler,
          frontend: fe2,
          certHarness: harness2,
          host: replay,
          repoRoot: ROOT,
        })
        expect(repRes.rounds[0]!.targets.map(t => t.name)).toEqual(["raw_len", "raw_rev"])
        expect(repRes.rounds[0]!.metaScore).toBe(res.rounds[0]!.metaScore)
        expect(repRes.rounds[1]!.metaScore).toBe(res.rounds[1]!.metaScore)
        expect(replay.remaining).toBe(0)
      } finally {
        ws2.dispose()
      }
    } finally {
      ws1.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)

  it("4. stateful Round 1 auto-rollback when new profile trace falsifies an uncertified Round 0 incumbent", async () => {
    const dir = mkdtempSync("/tmp/disp-stage1-rollback-")
    const slowFile = join(dir, "slow_rev_rb.disp")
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

    const ws = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    const s = ws as unknown as Session<Tree>
    try {
      const fe = loadNativeFrontend(s, { accelerateWasm: false, accelerateX86: true })
      const harness = loadX86CertHarness(ws, ROOT)

      // Round 0 starts with palindrome probes only -> buggy LLM `xs => xs` passes Round 0 & is MUCH faster!
      // Round 1's `IO.read_profile` delivers a real non-palindrome trace `"abcd"`:
      //   Disp detects the mismatch against ground-truth `base`, rolls back the buggy incumbent,
      //   records `"abcd"` as a counterexample, and re-runs LLM CEGIS in Round 1 to synthesize true O(n) rev!
      const nonPalTernary = s.dumpTernary(encodeStr(s, "abcd"))
      let profileReads = 0
      let llmCalls = 0
      const mem = new MemoryIoHost({
        cwd: dir,
        profileJson: () => {
          profileReads++
          if (profileReads === 1) return ""
          return JSON.stringify({
            schemaVersion: 1,
            workloads: { live: { runs: 1, lastRunAt: "2026-01-01T00:00:00Z" } },
            defs: { slow_rev: { name: "slow_rev", calls: 50, inclusiveSteps: 5000, selfSteps: 1000, samples: 1, lastWorkload: "live", updatedAt: "2026-01-01T00:00:00Z" } },
            traces: { slow_rev: [[nonPalTernary]] },
          })
        },
        execHandler: () => {
          llmCalls++
          if (llmCalls === 1) {
            return { exitCode: 0, stdout: "```disp\nraw slow_rev := {xs} => xs\n```\n", stderr: "" }
          }
          return {
            exitCode: 0,
            stdout: [
              "```disp",
              "raw let rec rev_acc := {xs, acc} => if (xs.is_nil) { acc } else { rev_acc(xs.tail, cons(xs.head, acc)) }",
              "raw slow_rev := {xs} => rev_acc(xs, [])",
              "```",
            ].join("\n"),
            stderr: "",
          }
        },
      })
      const host = new CapabilityGuardedHost(mem, {
        ...DEFAULT_STDIO_CAPS,
        fs: { allowAllRead: true, allowAllWrite: true },
        proc: { allowCommands: ["mock-llm"] },
      })

      const res = await runDispMetaOptimizer({
        targets: [
          {
            filePath: slowFile,
            fnName: "slow_rev",
            raw: true,
            weight: 2,
            makeSamples: sess => {
              const ss = sess as unknown as Session<Tree>
              return [
                [encodeStr(ss, "aba") as unknown as number],
                [encodeStr(ss, "aaaaaaaaaaaaaaaaaaaa") as unknown as number],
              ]
            },
          },
        ],
        rounds: 2,
        stateDir: "/rb",
        llmCmd: "mock-llm",
        maxLlmRounds: 1,
        simTopK: 2,
        requireCert: false,
        installLive: true,
        targetSpeedupPct: 300,
        session: ws,
        compiler,
        frontend: fe,
        certHarness: harness,
        host,
        repoRoot: ROOT,
      })

      expect(res.rounds.length).toBe(2)
      // Round 0 installed the palindrome-cheating identity rewrite (`llm_r1`)
      expect(res.rounds[0]!.targets[0]!.winner).toMatch(/^llm_r1\+x86_(opt|raw)$/)
      expect(res.rounds[0]!.targets[0]!.ceCount).toBe(0)
      // Round 1 caught the mismatch on newly observed `"abcd"`, recorded CE, rolled back, and installed true O(n) rev!
      expect(res.rounds[1]!.targets[0]!.ceCount).toBeGreaterThanOrEqual(1)
      expect(res.rounds[1]!.targets[0]!.llmCalls).toBe(1)
      expect(llmCalls).toBe(2)

      // Live installed function MUST now compute the TRUE reverse of non-palindromes!
      const slowRevH = res.targetHandles.get("slow_rev")!
      const out = ws.apply(slowRevH, encodeStr(s, "rollback-ok") as unknown as number)
      expect(ws.equal!(out, encodeStr(s, "ko-kcabllor") as unknown as number)).toBe(true)
    } finally {
      ws.dispose()
      rmSync(dir, { recursive: true, force: true })
    }
  }, 180_000)
})
