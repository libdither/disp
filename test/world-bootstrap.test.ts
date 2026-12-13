// Tests for verified core (`core/kernel.disp`) direct `t0-root` provenance via
// `lib/surface.disp`, persistent content-addressed verification caching,
// forged-root rejection, and `given` module parameterization.

import { afterEach, describe, expect, it } from "vitest"
import { existsSync, mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { verifiedModules } from "../src/elab/state.js"
import {
  classifyProvenance,
  getSessionProvenance,
  trustedKernelLocks,
  trustedSeedRootHash,
} from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const SURFACE = join(REPO, "lib", "surface.disp")

const tmpDirs: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}

function makeSession(): Session<Tree> {
  return getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName).createSession() as unknown as Session<Tree>
}

afterEach(() => {
  delete process.env.DISP_VERIFY_CACHE_DIR
  delete process.env.DISP_VERIFY_CACHE
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("verified core (t0-root) provenance and verification cache", () => {
  it("checks a module directly with pinned core (`lib/surface.disp`) and stamps `t0-root` provenance", () => {
    const dir = mkTmp("disp-core-world-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const modPath = join(dir, "good_core_mod.disp")
    writeFileSync(modPath, [
      `open use ${JSON.stringify(SURFACE)}`,
      `flip : Bool -> Bool := {b} => if (b) { false } else { true }`,
      `rec dbl : Nat -> Nat := {n} => if (is_zero(n)) { 0 } else { succ(succ(dbl(nat_pred(n)))) }`,
      `refl_zero : Eq(0, 0) := t`,
    ].join("\n"))

    const rootPath = join(dir, "root.disp")
    const s1 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(SURFACE)}\nopen use ${JSON.stringify(modPath)}\ntest flip(true) = false\ntest dbl(3) = 6\n`, rootPath, { session: s1 })
      const prov1 = getSessionProvenance(s1).find(p => p.label.includes("good_core_mod.disp"))
      expect(prov1).toBeDefined()
      expect(prov1!.tier).toBe("t0-root")
      expect(prov1!.checkerHash).toBe(trustedKernelLocks()!.defs.check_mod)
      expect(prov1!.fromCache).toBe(false)
      expect(existsSync(join(cacheDir, "verify-cache.json"))).toBe(true)
    } finally {
      s1.dispose?.()
    }

    // Second cold session hits the persistent verify-cache with identical `t0-root` provenance
    verifiedModules.delete(modPath)
    const s2 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(SURFACE)}\nopen use ${JSON.stringify(modPath)}\nx := dbl(2)\n`, rootPath, { session: s2 })
      const prov2 = getSessionProvenance(s2).find(p => p.label.includes("good_core_mod.disp"))
      expect(prov2).toBeDefined()
      expect(prov2!.tier).toBe("t0-root")
      expect(prov2!.checkerHash).toBe(trustedKernelLocks()!.defs.check_mod)
      expect(prov2!.fromCache).toBe(true)
    } finally {
      s2.dispose?.()
    }
  }, 60_000)

  it("rejects an ill-typed module with a diagnostic reason", () => {
    const dir = mkTmp("disp-core-bad-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const modPath = join(dir, "bad_core_mod.disp")
    writeFileSync(modPath, [
      `open use ${JSON.stringify(SURFACE)}`,
      `bad_nat : Nat := false`,
    ].join("\n"))

    const s = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(modPath)}\nx := bad_nat\n`, join(dir, "root.disp"), { session: s })
      ).toThrow(/failing entry: bad_nat \(/)
    } finally {
      s.dispose?.()
    }
  }, 60_000)

  it("classifies the pinned root hash as `t0-root` and unknown hashes as `unverified`", () => {
    const rootHash = trustedSeedRootHash()!
    expect(rootHash).toMatch(/^[0-9a-f]{64}$/)
    expect(classifyProvenance(rootHash)).toEqual({ tier: "t0-root", certChain: [rootHash], rootLockHash: rootHash })
    expect(classifyProvenance("0".repeat(64)).tier).toBe("unverified")
  })

  it("rejects unverified custom check_module by default and re-verifies barrel re-exports when opted out", () => {
    const dir = mkTmp("disp-reexport-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    // Weak module overrides `check_module` to accept anything, exporting a lie
    const weakPath = join(dir, "weak_mod.disp")
    writeFileSync(weakPath, [
      `open use ${JSON.stringify(SURFACE)}`,
      `let check_module := {_t, _r} => true`,
      `lie : Nat := false`,
    ].join("\n"))

    // Default provenance enforcement rejects `weak_mod.disp` before it can even load
    const s0 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(weakPath)}\nx := lie\n`, join(dir, "root0.disp"), { session: s0 })
      ).toThrow(/unverified checker provenance/)
    } finally {
      s0.dispose?.()
    }

    // Barrel re-exports `weak_mod` under the pinned `core/kernel.disp` checker (`t0-root`)
    const barrelPath = join(dir, "strict_barrel.disp")
    writeFileSync(barrelPath, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(weakPath)}`,
    ].join("\n"))

    // Even with `allowUnverified: true` allowing `weak_mod` to elaborate, the `t0-root` barrel still catches `lie`
    const s1 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(barrelPath)}\nx := lie\n`, join(dir, "root.disp"), { session: s1, allowUnverified: true })
      ).toThrow(/strict_barrel\.disp.*failing entry: lie \(/)
    } finally {
      s1.dispose?.()
    }

    // Same-checker barrel re-export (`t0-root` -> `t0-root`) skips redundant re-verification
    const goodPath = join(dir, "good_mod.disp")
    writeFileSync(goodPath, [
      `open use ${JSON.stringify(SURFACE)}`,
      `one : Nat := 1`,
    ].join("\n"))
    const goodBarrelPath = join(dir, "good_barrel.disp")
    writeFileSync(goodBarrelPath, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(goodPath)}`,
    ].join("\n"))

    const s2 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(goodBarrelPath)}\nx := one\n`, join(dir, "root2.disp"), { session: s2 })
      const provs = getSessionProvenance(s2)
      expect(provs.some(p => p.label.includes("good_mod.disp") && p.tier === "t0-root")).toBe(true)
      expect(provs.some(p => p.label.includes("good_barrel.disp"))).toBe(false)
    } finally {
      s2.dispose?.()
    }
  }, 60_000)
})
