// `T_1` soundness certificate (`lib/kernel/soundness_cert.disp`), checked by `T_0.5`
// (`seed/t05/surface.disp`): promotes `T_1`'s `check_module` into `cert-chain.json`
// only when `T_0.5` is itself grounded in `T_0`, giving the 3-link chain
// `T_1 -> T_0.5 -> T_0`, which world-parameterized `T_1` modules then inherit.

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
  lookupCertChain,
  sessionHashTree,
  trustedSeedRootHash,
} from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const T05_SURFACE = join(REPO, "seed", "t05", "surface.disp")
const T05_CERT = join(REPO, "seed", "t05", "soundness.disp")
const KERNEL_WORLD = join(REPO, "lib", "kernel", "world.disp")
const T1_CERT = join(REPO, "lib", "kernel", "soundness_cert.disp")

const tmpDirs: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}

function withSession<R>(f: (s: Session<Tree>) => R): R {
  const s = getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName).createSession() as unknown as Session<Tree>
  try { return f(s) } finally { s.dispose?.() }
}

/// Content hashes of `T_0.5`'s and `T_1`'s `check_module` trees.
function checkerHashes(dir: string): { t05: string; t1: string } {
  return withSession(s => {
    const decls = parseProgram([
      `let T05 := use raw ${JSON.stringify(T05_SURFACE)}`,
      `let W1 := use raw ${JSON.stringify(KERNEL_WORLD)}`,
      `t05_cm := T05.check_module`,
      `t1_cm := W1.check_module`,
    ].join("\n"), join(dir, "hashes.disp"), { session: s })
    const get = (n: string) => (decls.find(d => d.kind === "Def" && d.name === n) as { tree: Tree }).tree
    return { t05: sessionHashTree(s, get("t05_cm"))!, t1: sessionHashTree(s, get("t1_cm"))! }
  })
}

function loadCert(dir: string) {
  verifiedModules.delete(T1_CERT)
  return withSession(s => {
    parseProgram(`let C := use ${JSON.stringify(T1_CERT)}\nx := C.soundness_cert\n`, join(dir, "root.disp"), { session: s })
    return getSessionProvenance(s).find(p => p.label.includes("soundness_cert.disp"))
  })
}

afterEach(() => {
  verifiedModules.delete(T05_CERT)
  verifiedModules.delete(T1_CERT)
  delete process.env.DISP_VERIFY_CACHE_DIR
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("T_1 soundness certificate checked by T_0.5", () => {
  // The `T_1` certificate is checked once: its verdict, cached while `T_0.5` is still
  // ungrounded, promotes `T_1` on the cache-hit path once `T_0.5` is grounded.
  it("promotes T_1 to a 3-link `t0-grounded` chain only once T_0.5 is grounded, inherited (and cached) by `given World` modules", { timeout: 300_000 }, () => {
    const dir = mkTmp("disp-t1-cert-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir
    const t0 = trustedSeedRootHash()!
    const { t05, t1 } = checkerHashes(dir)
    expect(new Set([t0, t05, t1]).size).toBe(3)

    const ungrounded = loadCert(dir)
    expect(ungrounded).toBeDefined()
    expect(ungrounded!.checkerHash).toBe(t05)
    expect(ungrounded!.tier).toBe("unverified")
    expect(ungrounded!.fromCache).toBe(false)
    expect(lookupCertChain(t1)).toBeNull()
    expect(classifyProvenance(t1).tier).toBe("unverified")

    // Ground `T_0.5` in pinned `T_0` by actually checking `seed/t05/soundness.disp` under `T_0`.
    verifiedModules.delete(T05_CERT)
    const t05Prov = withSession(s => {
      parseProgram(`let C := use ${JSON.stringify(T05_CERT)}\nx := C.soundness_cert\n`, join(dir, "t05_root.disp"), { session: s })
      return getSessionProvenance(s).find(p => p.label.includes("soundness.disp"))
    })
    expect(t05Prov?.tier).toBe("t0-root")
    expect(t05Prov?.checkerHash).toBe(t0)
    expect(lookupCertChain(t05)?.certVerifyKey).toBe(t05Prov!.verifyKey)
    expect(classifyProvenance(t05)).toEqual({ tier: "t0-grounded", certChain: [t05, t0] })

    const prov = loadCert(dir)
    expect(prov).toBeDefined()
    expect(prov!.checkerHash).toBe(t05)
    expect(prov!.tier).toBe("t0-grounded")
    expect(prov!.fromCache).toBe(true)
    expect(prov!.verifyKey).toBe(ungrounded!.verifyKey)

    expect(existsSync(join(cacheDir, "cert-chain.json"))).toBe(true)
    const cert = lookupCertChain(t1)
    expect(cert?.checkedByHash).toBe(t05)
    expect(cert?.groundedInT0).toBe(true)
    expect(cert?.certVerifyKey).toBe(prov!.verifyKey)
    expect(classifyProvenance(t1)).toEqual({ tier: "t0-grounded", certChain: [t1, t05, t0] })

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
    expect(first?.certChain).toEqual([t1, t05, t0])
    expect(first?.fromCache).toBe(false)

    const second = polyProv()
    expect(second?.tier).toBe("t0-grounded")
    expect(second?.certChain).toEqual([t1, t05, t0])
    expect(second?.fromCache).toBe(true)
  })
})
