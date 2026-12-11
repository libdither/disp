import { describe, it, expect, afterEach } from "vitest"
import { copyFileSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { repoRoot } from "../src/eval/worktree.js"
import {
  FAST_CACHE_LOCK_REL,
  computeBundleSha256,
  computeViewDigest,
  createFastBundleInstaller,
  fastBundlePayloadPath,
  primaryFastBundleDir,
  verifyFastBundle,
  verifyFastBundleRuntimeSmoke,
  type FastBundlePayload,
  type FastCacheLockfile,
} from "../src/opt/fast-bundle.js"
import { createOptInstaller, runFile } from "../src/run.js"
import { autoCompileDispFiles } from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"

const ROOT = repoRoot()
const LOCK_PATH = join(ROOT, FAST_CACHE_LOCK_REL)
const BUNDLE_DIR = primaryFastBundleDir(ROOT)

const tempDirs: string[] = []
function makeTempDir(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tempDirs.push(dir)
  return dir
}

afterEach(() => {
  while (tempDirs.length > 0) {
    const d = tempDirs.pop()!
    rmSync(d, { recursive: true, force: true })
  }
})

function loadLock(): FastCacheLockfile {
  return JSON.parse(readFileSync(LOCK_PATH, "utf-8")) as FastCacheLockfile
}

function resignLock(lock: FastCacheLockfile): FastCacheLockfile {
  const views = lock.views.map(v => {
    const { viewDigest: _old, ...rest } = v
    return { ...rest, viewDigest: computeViewDigest(rest) }
  })
  const { bundleSha256: _oldB, ...restLock } = { ...lock, views }
  return { ...restLock, bundleSha256: computeBundleSha256(restLock) }
}

function clonePayload(lock: FastCacheLockfile, srcBundleDir: string): { dir: string; payloadPath: string; payload: FastBundlePayload } {
  const dir = makeTempDir("disp-fast-bundle-")
  const srcPath = fastBundlePayloadPath(lock.bundleSha256, srcBundleDir)
  const dstPath = fastBundlePayloadPath(lock.bundleSha256, dir)
  copyFileSync(srcPath, dstPath)
  const payload = JSON.parse(readFileSync(dstPath, "utf-8")) as FastBundlePayload
  return { dir, payloadPath: dstPath, payload }
}

describe("fast x86 bundle: hash-linked provenance & tamper detection", () => {
  it("verifies committed core/fast-cache.lock.json schema, digests, kernel pins, and cert chains", () => {
    const lock = loadLock()
    expect(lock.schemaVersion).toBe(1)
    expect(lock.views.length).toBeGreaterThanOrEqual(20)
    for (const v of lock.views) {
      expect(v.tvVerified).toBe(true)
      expect(v.certStage).toBe("ok")
      expect(v.certChain.length).toBe(6)
      const { viewDigest, ...rest } = v
      expect(computeViewDigest(rest)).toBe(viewDigest)
    }
    const { bundleSha256, ...body } = lock
    expect(computeBundleSha256(body)).toBe(bundleSha256)

    // Verify against live repo sources (payload may or may not exist in an unprimed checkout)
    const res = verifyFastBundle({ root: ROOT, lockPath: LOCK_PATH, bundleDir: BUNDLE_DIR })
    if (!res.ok) {
      expect(res.code).toBe("missing-payload")
      expect(res.tamper).toBe(false)
    } else {
      expect(res.ms).toBeLessThan(200)
      expect(res.viewsBySpecHash.size).toBe(lock.views.length)
      const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
      try {
        const smoke = verifyFastBundleRuntimeSmoke(s, res)
        expect(smoke.ok).toBe(true)
      } finally {
        s.dispose()
      }
    }
  })

  it("rejects tampered lockfile viewDigest, bundleSha256, forged kernel specHash, unverified view, and broken certChain", () => {
    const base = loadLock()
    const tmp = makeTempDir("disp-fast-lock-")

    // 1. Tampered view field without updating viewDigest
    const badView = structuredClone(base)
    badView.views[0]!.x86BytesLen += 1
    const p1 = join(tmp, "bad-view.lock.json")
    writeFileSync(p1, JSON.stringify(badView))
    const r1 = verifyFastBundle({ root: ROOT, lockPath: p1, bundleDir: tmp })
    expect(r1.ok).toBe(false)
    if (!r1.ok) {
      expect(r1.code).toBe("view-digest-mismatch")
      expect(r1.tamper).toBe(true)
    }

    // 2. Updated viewDigest without updating bundleSha256
    const badBundle = structuredClone(base)
    badBundle.views[0]!.x86BytesLen += 1
    const { viewDigest: _vd, ...vRest } = badBundle.views[0]!
    badBundle.views[0]!.viewDigest = computeViewDigest(vRest)
    const p2 = join(tmp, "bad-bundle.lock.json")
    writeFileSync(p2, JSON.stringify(badBundle))
    const r2 = verifyFastBundle({ root: ROOT, lockPath: p2, bundleDir: tmp })
    expect(r2.ok).toBe(false)
    if (!r2.ok) {
      expect(r2.code).toBe("lockfile-digest-mismatch")
      expect(r2.tamper).toBe(true)
    }

    // 3. Re-signed lockfile with forged kernel-pinned specHash -> caught by core/kernel.lock.json pin!
    const forgedKernel = structuredClone(base)
    const kView = forgedKernel.views.find(v => v.inKernelLock)!
    kView.specHash = "0".repeat(64)
    kView.certChain[1] = "0".repeat(64)
    const p3 = join(tmp, "forged-kernel.lock.json")
    writeFileSync(p3, JSON.stringify(resignLock(forgedKernel)))
    const r3 = verifyFastBundle({ root: ROOT, lockPath: p3, bundleDir: tmp })
    expect(r3.ok).toBe(false)
    if (!r3.ok) {
      expect(r3.code).toBe("kernel-lock-mismatch")
      expect(r3.tamper).toBe(true)
    }

    // 4. Re-signed lockfile with tvVerified=false -> rejected as unverified-view
    const unverified = structuredClone(base)
    unverified.views[0]!.tvVerified = false
    const p4 = join(tmp, "unverified.lock.json")
    writeFileSync(p4, JSON.stringify(resignLock(unverified)))
    const r4 = verifyFastBundle({ root: ROOT, lockPath: p4, bundleDir: tmp })
    expect(r4.ok).toBe(false)
    if (!r4.ok) {
      expect(r4.code).toBe("unverified-view")
      expect(r4.tamper).toBe(true)
    }

    // 5. Re-signed lockfile with broken certChain -> rejected as cert-chain-invalid
    const badChain = structuredClone(base)
    badChain.views[0]!.certChain[0] = "f".repeat(64)
    const p5 = join(tmp, "bad-chain.lock.json")
    writeFileSync(p5, JSON.stringify(resignLock(badChain)))
    const r5 = verifyFastBundle({ root: ROOT, lockPath: p5, bundleDir: tmp })
    expect(r5.ok).toBe(false)
    if (!r5.ok) {
      expect(r5.code).toBe("cert-chain-invalid")
      expect(r5.tamper).toBe(true)
    }
  })

  it("handles stale-inputs and missing-payload cleanly in auto mode and throws in require mode", () => {
    const base = loadLock()
    const tmp = makeTempDir("disp-fast-stale-")
    const stale = structuredClone(base)
    stale.inputs.coreSourcesSha256 = "a".repeat(64)
    const staleLockPath = join(tmp, "stale.lock.json")
    writeFileSync(staleLockPath, JSON.stringify(resignLock(stale)))

    const rStale = verifyFastBundle({ root: ROOT, lockPath: staleLockPath, bundleDir: tmp })
    expect(rStale.ok).toBe(false)
    if (!rStale.ok) {
      expect(rStale.code).toBe("stale-inputs")
      expect(rStale.tamper).toBe(false)
    }

    const rMissing = verifyFastBundle({ root: ROOT, lockPath: LOCK_PATH, bundleDir: tmp })
    expect(rMissing.ok).toBe(false)
    if (!rMissing.ok) {
      expect(rMissing.code).toBe("missing-payload")
      expect(rMissing.tamper).toBe(false)
    }

    const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    try {
      expect(createFastBundleInstaller(s, { mode: "auto", root: ROOT, lockPath: staleLockPath, bundleDir: tmp })).toBeNull()
      expect(() => createFastBundleInstaller(s, { mode: "require", root: ROOT, lockPath: staleLockPath, bundleDir: tmp })).toThrow(/stale-inputs/)
      expect(createFastBundleInstaller(s, { mode: "auto", root: ROOT, lockPath: LOCK_PATH, bundleDir: tmp })).toBeNull()
      expect(() => createFastBundleInstaller(s, { mode: "require", root: ROOT, lockPath: LOCK_PATH, bundleDir: tmp })).toThrow(/missing-payload/)
      expect(createFastBundleInstaller(s, { mode: "off", root: ROOT, lockPath: LOCK_PATH, bundleDir: tmp })).toBeNull()
    } finally {
      s.dispose()
    }
  })

  it("detects 1-bit machine-code tamper, 1-bit tconsts tamper, smoke-parity mismatch, and runs core/kernel.test.disp cleanly", () => {
    const live = verifyFastBundle({ root: ROOT, lockPath: LOCK_PATH, bundleDir: BUNDLE_DIR })
    if (!live.ok) {
      // Skip binary-payload assertions only when no payload has been minted yet in a cold worktree
      expect(live.code).toBe("missing-payload")
      return
    }
    const lock = live.lock
    const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    try {
      // 1. 1-bit machine-code tamper -> hard fail even in auto mode!
      const c1 = clonePayload(lock, BUNDLE_DIR)
      const rawBytes = Buffer.from(c1.payload.views[0]!.bytesB64, "base64")
      rawBytes[0] = rawBytes[0]! ^ 0x01
      c1.payload.views[0]!.bytesB64 = rawBytes.toString("base64")
      writeFileSync(c1.payloadPath, JSON.stringify(c1.payload))
      const t1 = verifyFastBundle({ root: ROOT, lockPath: LOCK_PATH, bundleDir: c1.dir })
      expect(t1.ok).toBe(false)
      if (!t1.ok) {
        expect(t1.code).toBe("x86-bytes-tampered")
        expect(t1.tamper).toBe(true)
      }
      expect(() => createFastBundleInstaller(s, { mode: "auto", root: ROOT, lockPath: LOCK_PATH, bundleDir: c1.dir })).toThrow(/x86-bytes-tampered/)

      // 2. 1-bit tconsts DAG tamper -> hard fail even in auto mode!
      const c2 = clonePayload(lock, BUNDLE_DIR)
      const tcView = c2.payload.views.find(v => v.tconstsDag !== null)!
      if (tcView.tconstsDag?.dag) {
        tcView.tconstsDag = { dag: [...tcView.tconstsDag.dag, 0] }
      } else {
        tcView.tconstsDag = { ternary: tcView.tconstsDag?.ternary === "0" ? "10" : "0" }
      }
      writeFileSync(c2.payloadPath, JSON.stringify(c2.payload))
      const t2 = verifyFastBundle({ root: ROOT, lockPath: LOCK_PATH, bundleDir: c2.dir })
      expect(t2.ok).toBe(false)
      if (!t2.ok) {
        expect(t2.code).toBe("tconsts-tampered")
        expect(t2.tamper).toBe(true)
      }
      expect(() => createFastBundleInstaller(s, { mode: "auto", root: ROOT, lockPath: LOCK_PATH, bundleDir: c2.dir })).toThrow(/tconsts-tampered/)

      // 2b. 1-bit specsDag tamper -> hard fail even in auto mode!
      const c2b = clonePayload(lock, BUNDLE_DIR)
      if (c2b.payload.specsDag.dag) {
        c2b.payload.specsDag = { dag: [...c2b.payload.specsDag.dag, 0] }
      } else {
        c2b.payload.specsDag = { ternary: c2b.payload.specsDag.ternary === "0" ? "10" : "0" }
      }
      writeFileSync(c2b.payloadPath, JSON.stringify(c2b.payload))
      const t2b = verifyFastBundle({ root: ROOT, lockPath: LOCK_PATH, bundleDir: c2b.dir })
      expect(t2b.ok).toBe(false)
      if (!t2b.ok) {
        expect(t2b.code).toBe("specs-dag-tampered")
        expect(t2b.tamper).toBe(true)
      }
      expect(() => createFastBundleInstaller(s, { mode: "auto", root: ROOT, lockPath: LOCK_PATH, bundleDir: c2b.dir })).toThrow(/specs-dag-tampered/)

      // 3. Smoke-parity mismatch -> rejected on live RWX execution!
      const badSmoke = structuredClone(lock)
      badSmoke.smokeCheck.cases[0]!.expectedTernary = badSmoke.smokeCheck.cases[0]!.expectedTernary === "0" ? "10" : "0"
      const badSmokeResigned = resignLock(badSmoke)
      const c3Dir = makeTempDir("disp-fast-smoke-")
      const badSmokeLockPath = join(c3Dir, "smoke.lock.json")
      writeFileSync(badSmokeLockPath, JSON.stringify(badSmokeResigned))
      const smokePayload = structuredClone(live.payload)
      smokePayload.bundleSha256 = badSmokeResigned.bundleSha256
      for (let i = 0; i < smokePayload.views.length; i++) {
        smokePayload.views[i]!.viewDigest = badSmokeResigned.views[i]!.viewDigest
      }
      writeFileSync(fastBundlePayloadPath(badSmokeResigned.bundleSha256, c3Dir), JSON.stringify(smokePayload))
      expect(() => createFastBundleInstaller(s, { mode: "auto", root: ROOT, lockPath: badSmokeLockPath, bundleDir: c3Dir })).toThrow(/smoke-parity-failed/)

      // 4. End-to-end live install through `createOptInstaller` on `core/kernel.test.disp`
      const inst = createOptInstaller(s as unknown as Session<Tree>, {
        objective: "x86-latency",
        fastBundleMode: "require",
        fastBundleLockPath: LOCK_PATH,
        fastBundleDir: BUNDLE_DIR,
        repoRoot: ROOT,
      })
      expect(inst).not.toBeNull()
      const res = runFile(resolve(ROOT, "core/kernel.test.disp"), {
        session: s as unknown as Session<Tree>,
        onParseItem: inst!.onParseItem,
      })
      expect(res.failed).toEqual([])
      expect(res.passed).toBe(res.tests)
      expect(inst!.installed.some(x => x.includes("@fast-x86"))).toBe(true)
    } finally {
      s.dispose()
    }
  })

  it("regression: autoCompileDispFiles does not lower eta-alias wrapper v_call into a self-loop", () => {
    const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
    try {
      const { compiled } = autoCompileDispFiles(s, [resolve(ROOT, "core/sym_machine.disp")], {
        raw: true,
        filterNames: new Set(["m_step_env"]),
      })
      expect(compiled.length).toBe(1)
      const fns = compiled[0]!.foModule.fns
      for (let i = 0; i < fns.length; i++) {
        const body = fns[i]!.body
        const isUnconditionalSelfLoop = body.tag === "call" && body.fnIdx === i
        expect(isUnconditionalSelfLoop, `fn #${i} (${fns[i]!.name}) lowered to unconditional self-loop`).toBe(false)
      }
    } finally {
      s.dispose()
    }
  })
})
