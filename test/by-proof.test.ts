// End-to-end tests for P2.2: optional explicit kernel proof scripts (`x : T := v by <proof>`).
// Verifies that:
//   1. Valid explicit `ProofOp` / `tactics.disp` scripts bypass `auto.disp` search (even when
//      `seed_depth = 0`) and verify directly under pinned `core/kernel.disp` (`t0-root` provenance).
//   2. Mixed modules (some entries with `by`, others auto-synthesized, plus `let ... by`) work seamlessly.
//   3. Invalid or lying `by` proofs are rejected by pinned `check_module_eff` (no cache poisoning).
//   4. `by` remains contextual (still usable as an ordinary identifier / top-level binding name).

import { afterEach, describe, expect, it } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { verifiedModules } from "../src/elab/state.js"
import { getSessionProvenance, trustedEffRootHash, trustedKernelLocks } from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const SURFACE = join(REPO, "lib", "surface.disp")
const TACTICS = join(REPO, "lib", "theories", "tactics.disp")

const tmpDirs: string[] = []
const createdMods: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}
function writeMod(dir: string, name: string, content: string): string {
  const p = join(dir, name)
  writeFileSync(p, content)
  createdMods.push(p)
  return p
}
const makeSession = () =>
  getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName).createSession() as unknown as Session<Tree>

afterEach(() => {
  while (createdMods.length > 0) verifiedModules.delete(createdMods.pop()!)
  delete process.env.DISP_VERIFY_CACHE_DIR
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("P2.2 explicit `by <proof>` kernel proof scripts", () => {
  it("accepts valid explicit `ProofOp` & `tactics.disp` scripts with `t0-root` provenance even at `seed_depth = 0`", () => {
    const dir = mkTmp("disp-by-ok-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    const mod = writeMod(dir, "by_ok.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use raw ${JSON.stringify(TACTICS)}`,
      `let elab_settings := cons(pair("seed_depth", 0), elab_settings)`,
      // Explicit `by` proof on a simple predicate entry
      `ok_nat : Nat := 3 by p_check(1024)`,
      // Explicit `by` proof on a Pi function (`pi_check` -> `p_check`)
      `ok_inc : Nat -> Nat := {n} => succ(n) by pi_check(1024).with_k(p_check(1024))`,
      // Explicit `by` proof using progressive effect-peeling tactics (`reify_eff` + `peel_bool`)
      // Note: impossible for `auto.disp` at `seed_depth = 0`, yet accepted via `by` under `t0-root`!
      `ok_not_inv : {b : Bool} -> Eq(not(not(b)), b) :=> qed by reify_eff(0, {`,
      `  u <- pi_check(1024)`,
      `  _ <- peel(peel_bool, by_bool(u, 1))`,
      `  p_check(1024)`,
      `})`,
      // Explicit `by` proof on a private checked `let`
      `let ok_eq : Eq(succ(0), 1) := qed by p_check(1024)`,
      // Auto-synthesized entry in the same module (no `by`)
      `auto_id : {x : Nat} -> Nat :=> x`,
    ].join("\n"))

    const s = makeSession()
    try {
      const decls = parseProgram(
        `open use ${JSON.stringify(SURFACE)}\nopen use ${JSON.stringify(mod)}\ntest ok_inc(ok_nat) = 4\ntest auto_id(2) = 2\n`,
        join(dir, "root.disp"),
        { session: s },
      )
      const prov = getSessionProvenance(s).find(p => p.label.includes("by_ok.disp"))
      expect(prov).toBeDefined()
      expect(prov!.tier).toBe("t0-root")
      expect(prov!.checkerHash).toBe(trustedKernelLocks()!.defs.check_mod)
      expect(prov!.certChain?.slice(0, 2)).toEqual([trustedEffRootHash(), prov!.checkerHash])
      const tests = decls.filter(d => d.kind === "Test")
      expect(tests.length).toBe(2)
      for (const t of tests) expect(t.kind === "Test" && s.equal!(t.lhs, t.rhs)).toBe(true)
    } finally {
      s.dispose?.()
    }
  }, 60_000)

  it("rejects lying or malformed `by <proof>` scripts directly in pinned `check_module_eff`", () => {
    const dir = mkTmp("disp-by-bad-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    const lieMod = writeMod(dir, "by_lie.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use raw ${JSON.stringify(TACTICS)}`,
      `lie : Empty := t by p_check(64)`,
    ].join("\n"))

    const wrongOpMod = writeMod(dir, "by_wrong_op.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use raw ${JSON.stringify(TACTICS)}`,
      `ok_val : Nat := 3 by pi_check(64)`,
    ].join("\n"))

    for (const mod of [lieMod, wrongOpMod]) {
      const s = makeSession()
      try {
        expect(() =>
          parseProgram(`open use ${JSON.stringify(mod)}\n`, join(dir, "root.disp"), { session: s }),
        ).toThrow(/type check failed/)
      } finally {
        s.dispose?.()
      }
    }
  }, 60_000)

  it("keeps `by` contextual as an ordinary identifier and works under `checkRoot: true`", () => {
    const dir = mkTmp("disp-by-ctx-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    const s = makeSession()
    try {
      const decls = parseProgram(
        [
          `open use ${JSON.stringify(SURFACE)}`,
          `open use raw ${JSON.stringify(TACTICS)}`,
          `a : Nat := 3`,
          `by := 42`,
          `sum_ok : Nat := succ(by) by p_check(4096)`,
          `test sum_ok = 43`,
        ].join("\n"),
        join(dir, "ctx_root.disp"),
        { session: s, checkRoot: true },
      )
      const prov = getSessionProvenance(s).find(p => p.label.includes("ctx_root.disp"))
      expect(prov?.tier).toBe("t0-root")
      const t = decls.find(d => d.kind === "Test")!
      expect(t.kind === "Test" && s.equal!(t.lhs, t.rhs)).toBe(true)
    } finally {
      s.dispose?.()
    }
  }, 60_000)
})
