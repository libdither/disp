// Self-certifying custom kernels (`lib/cert.disp`) verified directly under the
// pinned Lean 4 / Rocq 9 core root (`core/kernel.lock.json`, `t0-root` provenance).

import { afterEach, describe, expect, it } from "vitest"
import { mkdtempSync, rmSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { verifiedModules } from "../src/elab/state.js"
import { getSessionProvenance, trustedSeedRootHash } from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const CERT_MOD = join(REPO, "lib", "cert.disp")

const tmpDirs: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}

afterEach(() => {
  verifiedModules.delete(CERT_MOD)
  delete process.env.DISP_VERIFY_CACHE_DIR
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("self-certifying SoundPredKernel checked directly by pinned core (`t0-root`)", () => {
  it("verifies `lib/cert.disp` directly under `core/kernel.lock.json` (`t0-root`)", () => {
    const dir = mkTmp("disp-cert-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const s = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName).createSession() as unknown as Session<Tree>
    try {
      parseProgram(
        `open use ${JSON.stringify(join(REPO, "lib", "surface.disp"))}\nopen use ${JSON.stringify(CERT_MOD)}\nx := run_sound_kernel(direct_kernel, Nat, 3)\n`,
        join(dir, "root.disp"),
        { session: s },
      )
      const prov = getSessionProvenance(s).find(p => p.label.includes("cert.disp"))
      expect(prov).toBeDefined()
      expect(prov!.tier).toBe("t0-root")
      expect(prov!.checkerHash).toBe(trustedSeedRootHash())
    } finally {
      s.dispose?.()
    }
  }, 60_000)
})
