// `T_1` soundness certificate (`lib/kernel/soundness_cert.disp`), checked directly by
// pinned `T_0` (`seed/surface.disp`) using JIT-compiled `seed_engine`: promotes `T_1`'s
// `check_module` into `cert-chain.json` with the 2-link chain `T_1 -> T_0`, which
// world-parameterized `T_1` modules then inherit.

import { afterEach, describe, expect, it } from "vitest"
import { existsSync, mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { wasmEvalAvailable, wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { verifiedModules } from "../src/elab/state.js"
import { RefinementStore } from "../src/opt/store.js"
import { createOptInstaller } from "../src/run.js"
import { populateSeedAutoViews } from "../evaluators/wasm-eval/flywheel/kernel-accel.js"
import {
  classifyProvenance,
  getSessionProvenance,
  lookupCertChain,
  sessionHashTree,
  trustedSeedRootHash,
} from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const KERNEL_WORLD = join(REPO, "lib", "kernel", "world.disp")
const T1_CERT = join(REPO, "lib", "kernel", "soundness_cert.disp")

const tmpDirs: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}

function withSession<R>(f: (s: Session<Tree>) => R): R {
  const s = wasmEvalBackend.createSession() as unknown as Session<Tree>
  try { return f(s) } finally { s.dispose?.() }
}

/// Content hash of `T_1`'s `check_module` tree.
function t1CheckerHash(dir: string): string {
  return withSession(s => {
    const decls = parseProgram([
      `let W1 := use raw ${JSON.stringify(KERNEL_WORLD)}`,
      `t1_cm := W1.check_module`,
    ].join("\n"), join(dir, "hashes.disp"), { session: s })
    const d = decls.find(d => d.kind === "Def" && d.name === "t1_cm") as { tree: Tree }
    return sessionHashTree(s, d.tree)!
  })
}

function loadCert(dir: string, storeDir: string) {
  verifiedModules.delete(T1_CERT)
  const s = wasmEvalBackend.createSession() as WasmEvalSession
  try {
    const installer = createOptInstaller(s as unknown as Session<Tree>, {
      objective: "x86-latency",
      storeDir,
    })
    parseProgram(`let C := use ${JSON.stringify(T1_CERT)}\nx := C.soundness_cert\n`, join(dir, "root.disp"), {
      session: s as unknown as Session<Tree>,
      onItem: installer?.onParseItem,
    })
    return getSessionProvenance(s as unknown as Session<Tree>).find(p => p.label.includes("soundness_cert.disp"))
  } finally {
    s.dispose()
  }
}

afterEach(() => {
  verifiedModules.delete(T1_CERT)
  delete process.env.DISP_VERIFY_CACHE_DIR
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("T_1 soundness certificate checked directly by T_0", () => {
  it.skipIf(!wasmEvalAvailable())(
    "promotes T_1 directly to `t0-grounded` (`T_1 -> T_0`), inherited (and cached) by `given World` modules",
    { timeout: 120_000 },
    () => {
      const dir = mkTmp("disp-t1-cert-")
      const cacheDir = mkTmp("disp-vcache-")
      const storeDir = mkTmp("disp-t1-store-")
      populateSeedAutoViews(new RefinementStore(storeDir), {
        certifyInKernel: false,
        verifyCompilerTheorem: false,
      })
      process.env.DISP_VERIFY_CACHE_DIR = cacheDir
      const t0 = trustedSeedRootHash()!
      const t1 = t1CheckerHash(dir)
      expect(t1).not.toBe(t0)
      expect(lookupCertChain(t1)).toBeNull()
      expect(classifyProvenance(t1).tier).toBe("unverified")

      // Check `lib/kernel/soundness_cert.disp` directly under pinned `T_0` (`t0-root`).
      const prov = loadCert(dir, storeDir)
      expect(prov).toBeDefined()
      expect(prov!.checkerHash).toBe(t0)
      expect(prov!.tier).toBe("t0-root")
      expect(prov!.fromCache).toBe(false)

      expect(existsSync(join(cacheDir, "cert-chain.json"))).toBe(true)
      const cert = lookupCertChain(t1)
      expect(cert?.checkedByHash).toBe(t0)
      expect(cert?.groundedInT0).toBe(true)
      expect(cert?.certVerifyKey).toBe(prov!.verifyKey)
      expect(classifyProvenance(t1)).toEqual({ tier: "t0-grounded", certChain: [t1, t0] })

      // Re-loading hits the disk verify cache with the same `t0-root` provenance.
      const cached = loadCert(dir, storeDir)
      expect(cached?.tier).toBe("t0-root")
      expect(cached?.fromCache).toBe(true)
      expect(cached?.verifyKey).toBe(prov!.verifyKey)

      // A module parameterized over `given World`, defaulting to the full `T_1` kernel.
      const polyMod = join(dir, "t1_poly.disp")
      writeFileSync(polyMod, [
        `given World : World.Any := use ${JSON.stringify(KERNEL_WORLD)}`,
        `open World`,
        `unit_id : Unit -> Unit := {u} => u`,
        `nat_succ : Nat -> Nat := {n} => succ(n)`,
        `refl_zero : Eq(zero, zero) := t`,
      ].join("\n"))
      const rootSrc = `let M := use ${JSON.stringify(polyMod)} {}\nx := M.nat_succ\n`
      const polyProv = () => withSession(s => {
        parseProgram(rootSrc, join(dir, "poly_root.disp"), { session: s })
        return getSessionProvenance(s).find(p => p.label.includes("t1_poly.disp"))
      })

      const first = polyProv()
      expect(first?.checkerHash).toBe(t1)
      expect(first?.tier).toBe("t0-grounded")
      expect(first?.certChain).toEqual([t1, t0])
      expect(first?.fromCache).toBe(false)

      const second = polyProv()
      expect(second?.checkerHash).toBe(t1)
      expect(second?.tier).toBe("t0-grounded")
      expect(second?.certChain).toEqual([t1, t0])
      expect(second?.fromCache).toBe(true)
    },
  )
})
