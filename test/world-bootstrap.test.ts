// Tests for verified seed (`T_0`) world adapter (`seed/surface.disp`),
// `given World` module parameterization (`open World`), persistent
// content-addressed verification caching, and `T_0` provenance tracking.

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
  recordCertChain,
  sessionHashTree,
  trustedSeedRootHash,
} from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const SEED_SURFACE = join(REPO, "seed", "surface.disp")
const T05_SURFACE = join(REPO, "seed", "t05", "surface.disp")
const T05_SOUNDNESS = join(REPO, "seed", "t05", "soundness.disp")
const T05_TIER0 = join(REPO, "seed", "t05", "tier0_check.disp")
const KERNEL_WORLD = join(REPO, "lib", "kernel", "world.disp")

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

describe("seed world (T_0), given World parameterization, and verification cache", () => {
  it("checks a module directly with pinned T_0 (`seed/surface.disp`) and stamps `t0-root` provenance", () => {
    const dir = mkTmp("disp-seed-world-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const modPath = join(dir, "good_seed_mod.disp")
    writeFileSync(modPath, [
      `open use ${JSON.stringify(SEED_SURFACE)}`,
      `flip : Bool -> Bool := {b} => if (b) { false } else { true }`,
      `rec dbl : Nat -> Nat := {n} => if (is_zero(n)) { 0 } else { succ(succ(dbl(nat_pred(n)))) }`,
      `refl_zero : Eq(0, 0) := t`,
    ].join("\n"))

    const rootPath = join(dir, "root.disp")
    const rootSrc = `let M := use ${JSON.stringify(modPath)}\nres := M.dbl(t)\n`

    const s1 = makeSession()
    try {
      const decls = parseProgram(rootSrc, rootPath, { session: s1 })
      const res = decls.find(d => d.kind === "Def" && d.name === "res")
      expect(res && res.kind === "Def").toBe(true)

      const prov = getSessionProvenance(s1)
      const hit = prov.find(p => p.label.includes("good_seed_mod.disp"))
      expect(hit).toBeDefined()
      expect(hit!.tier).toBe("t0-root")
      expect(hit!.checkerHash).toBe(trustedSeedRootHash())
      expect(hit!.fromCache).toBe(false)
      expect(existsSync(join(cacheDir, "verify-cache.json"))).toBe(true)
    } finally {
      s1.dispose?.()
    }

    // Clear in-process `verifiedModules` to simulate a fresh process; disk verify-cache must hit.
    verifiedModules.delete(modPath)
    const s2 = makeSession()
    try {
      parseProgram(rootSrc, rootPath, { session: s2 })
      const prov2 = getSessionProvenance(s2)
      const hit2 = prov2.find(p => p.label.includes("good_seed_mod.disp"))
      expect(hit2).toBeDefined()
      expect(hit2!.tier).toBe("t0-root")
      expect(hit2!.fromCache).toBe(true)
    } finally {
      s2.dispose?.()
    }

    // Modified file at a fresh path (new Merkle hash) misses the cache and catches the new error.
    const editedPath = join(dir, "good_seed_mod_edited.disp")
    writeFileSync(editedPath, [
      `open use ${JSON.stringify(SEED_SURFACE)}`,
      `flip : Bool -> Bool := {b} => if (b) { false } else { true }`,
      `rec dbl : Nat -> Nat := {n} => if (is_zero(n)) { 0 } else { succ(succ(dbl(nat_pred(n)))) }`,
      `refl_zero : Eq(0, 1) := t`,
    ].join("\n"))
    const s3 = makeSession()
    try {
      expect(() => parseProgram(`let M := use ${JSON.stringify(editedPath)}\nres := M.dbl(t)\n`, rootPath, { session: s3 }))
        .toThrow(/type check failed.*refl_zero/)
    } finally {
      s3.dispose?.()
    }
  })

  it("rejects ill-typed modules under `seed/surface.disp` and invalidates cache on edits", () => {
    const dir = mkTmp("disp-seed-reject-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const modPath = join(dir, "bad_seed_mod.disp")
    writeFileSync(modPath, [
      `open use ${JSON.stringify(SEED_SURFACE)}`,
      `lie : Unit -> Empty := {_u} => t`,
    ].join("\n"))

    const rootPath = join(dir, "root.disp")
    const rootSrc = `let M := use ${JSON.stringify(modPath)}\nx := M.lie\n`

    const s1 = makeSession()
    try {
      expect(() => parseProgram(rootSrc, rootPath, { session: s1 })).toThrow(/type check failed.*lie/)
    } finally {
      s1.dispose?.()
    }
  })

  it("refuses `t0-root` provenance for forged `seed_root` trees", () => {
    const dir = mkTmp("disp-seed-forge-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const fakeWorld = join(dir, "fake_world.disp")
    writeFileSync(fakeWorld, [
      `raw {`,
      `  open use raw ${JSON.stringify(SEED_SURFACE)}`,
      `  Unit := TUnit`,
      `  Empty := TEmpty`,
      `  true := t`,
      `  make_record := {names, vals} => pair(names, vals)`,
      `  list_const := {x} => x`,
      `  evil_root := {_d, _f, _e} => true`,
      `  check_module := {_t, _r} => true`,
      `  elab_settings := [pair("Pi", TPi), pair("seed_root", evil_root)]`,
      `}`,
    ].join("\n"))

    const modPath = join(dir, "forged_mod.disp")
    writeFileSync(modPath, [
      `open use ${JSON.stringify(fakeWorld)}`,
      `lie : Unit -> Empty := {_u} => t`,
    ].join("\n"))

    const rootPath = join(dir, "root.disp")
    const s = makeSession()
    try {
      parseProgram(`let M := use ${JSON.stringify(modPath)}\nx := M.lie\n`, rootPath, { session: s })
      const hit = getSessionProvenance(s).find(p => p.label.includes("forged_mod.disp"))
      expect(hit).toBeDefined()
      expect(hit!.tier).toBe("unverified")
    } finally {
      s.dispose?.()
    }
  })

  it("parameterizes a module over `given World` (`open World`) across T_0 and T_1 with identical raw trees", () => {
    const dir = mkTmp("disp-given-world-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const polyMod = join(dir, "arith_poly.disp")
    writeFileSync(polyMod, [
      `given World : World.Any := use ${JSON.stringify(SEED_SURFACE)}`,
      `open World`,
      `raw {`,
      `  open use raw ${JSON.stringify(join(REPO, "lib", "prelude.disp"))}`,
      `  id_nat : Nat -> Nat := {n} => n`,
      `  inc_nat : Nat -> Nat := {n} => succ(n)`,
      `}`,
    ].join("\n"))

    const rootPath = join(dir, "root.disp")
    const rootSrc = [
      `let M_raw := use raw ${JSON.stringify(polyMod)} {}`,
      `let M_t0  := use ${JSON.stringify(polyMod)} {}`,
      `let M_t1  := use ${JSON.stringify(polyMod)} { World := use ${JSON.stringify(KERNEL_WORLD)} }`,
      `eq_t0 := M_raw.inc_nat`,
      `eq_t0_chk := M_t0.inc_nat`,
      `eq_t1_chk := M_t1.inc_nat`,
    ].join("\n")

    const s = makeSession()
    try {
      const decls = parseProgram(rootSrc, rootPath, { session: s })
      const get = (n: string) => (decls.find(d => d.kind === "Def" && d.name === n) as any).tree
      expect(s.equal!(get("eq_t0"), get("eq_t0_chk"))).toBe(true)
      expect(s.equal!(get("eq_t0"), get("eq_t1_chk"))).toBe(true)

      const prov = getSessionProvenance(s).filter(p => p.label.includes("arith_poly.disp"))
      expect(prov.some(p => p.tier === "t0-root")).toBe(true)
      expect(prov.some(p => p.tier === "unverified")).toBe(true)
    } finally {
      s.dispose?.()
    }
  })

  it("tracks transitive `t0-grounded` provenance chains via `cert-chain.json`", () => {
    const cacheDir = mkTmp("disp-cert-chain-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const t0 = trustedSeedRootHash()!
    expect(t0).toMatch(/^[0-9a-f]{64}$/)
    expect(classifyProvenance(t0).tier).toBe("t0-root")

    const t05Hash = "a".repeat(64)
    const t1Hash = "b".repeat(64)
    expect(classifyProvenance(t05Hash).tier).toBe("unverified")

    recordCertChain({
      checkerHash: t05Hash,
      checkedByHash: t0,
      certVerifyKey: "c".repeat(64),
      groundedInT0: true,
      label: "T_0.5",
      verifiedAt: new Date().toISOString(),
    })
    recordCertChain({
      checkerHash: t1Hash,
      checkedByHash: t05Hash,
      certVerifyKey: "d".repeat(64),
      groundedInT0: true,
      label: "T_1",
      verifiedAt: new Date().toISOString(),
    })

    expect(lookupCertChain(t05Hash)?.groundedInT0).toBe(true)
    const p05 = classifyProvenance(t05Hash)
    expect(p05.tier).toBe("t0-grounded")
    expect(p05.certChain).toEqual([t05Hash, t0])

    const p1 = classifyProvenance(t1Hash)
    expect(p1.tier).toBe("t0-grounded")
    expect(p1.certChain).toEqual([t1Hash, t05Hash, t0])
  })

  it("checks a module under T_0.5 (`seed/t05/surface.disp`) and refuses spoofed `cert_chain` without `soundness_cert`", () => {
    const dir = mkTmp("disp-t05-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    const modPath = join(dir, "t05_mod.disp")
    writeFileSync(modPath, [
      `open use ${JSON.stringify(T05_SURFACE)}`,
      `Pt := Record(cons(Nat, cons(Bool, nil)))`,
      `mk_pt : Nat -> Bool -> Pt := {n, b} => pair(n, b)`,
      `rec len : List(Nat) -> Nat := {xs} => if (is_nil(xs)) { 0 } else { succ(len(xs.snd)) }`,
      `ok_ty : Type_0 := List(Nat)`,
    ].join("\n"))

    const rootPath = join(dir, "root.disp")
    const s1 = makeSession()
    try {
      parseProgram(`let M := use ${JSON.stringify(modPath)}\nx := M.mk_pt\n`, rootPath, { session: s1 })
      const hit = getSessionProvenance(s1).find(p => p.label.includes("t05_mod.disp"))
      expect(hit).toBeDefined()
      // Not yet certified in `cert-chain.json`, so provenance is `unverified` until `soundness_cert` runs.
      expect(hit!.tier).toBe("unverified")
    } finally {
      s1.dispose?.()
    }

    // Attempting to spoof `cert_chain` under `T_0` with a trivial `Eq` binding must NOT promote the target checker.
    const spoofPath = join(dir, "spoof_cert.disp")
    writeFileSync(spoofPath, [
      `open use ${JSON.stringify(SEED_SURFACE)}`,
      `let T05 := use raw ${JSON.stringify(T05_SURFACE)}`,
      `elab_settings := cons(pair("cert_chain", pair(T05.check_module, 0)), elab_settings)`,
      `soundness_cert : Eq(T05.check_module, T05.check_module) := t`,
    ].join("\n"))

    const s2 = makeSession()
    try {
      parseProgram(`let S := use ${JSON.stringify(spoofPath)}\nx := S.soundness_cert\n`, rootPath, { session: s2 })
      // `t05_mod`'s checker hash must STILL not be in `cert-chain.json` (no `TEmpty` in `soundness_cert`).
      const hit2 = getSessionProvenance(s2).find(p => p.label.includes("spoof_cert.disp"))
      expect(hit2?.tier).toBe("t0-root")
      expect(existsSync(join(cacheDir, "cert-chain.json"))).toBe(false)
    } finally {
      s2.dispose?.()
    }
  })

  it("promotes T_0.5 through its T_0-checked `soundness_cert`, grounding T_0.5-checked modules in T_0", () => {
    const dir = mkTmp("disp-t05-cert-")
    const cacheDir = mkTmp("disp-vcache-")
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir
    const rootPath = join(dir, "root.disp")
    const t0 = trustedSeedRootHash()!

    let t05Hash: string | null = null
    const s1 = makeSession()
    try {
      const decls = parseProgram([
        `let S := use ${JSON.stringify(T05_SOUNDNESS)}`,
        `let T05 := use raw ${JSON.stringify(T05_SURFACE)}`,
        `chk := T05.check_module`,
      ].join("\n"), rootPath, { session: s1 })
      const chk = decls.find(d => d.kind === "Def" && d.name === "chk") as any
      t05Hash = sessionHashTree(s1, chk.tree)
      expect(t05Hash).toMatch(/^[0-9a-f]{64}$/)

      const hit = getSessionProvenance(s1).find(p => p.label.includes("t05/soundness.disp"))
      expect(hit).toBeDefined()
      expect(hit!.tier).toBe("t0-root")
      expect(hit!.checkerHash).toBe(t0)
      expect(existsSync(join(cacheDir, "cert-chain.json"))).toBe(true)
      expect(lookupCertChain(t05Hash!)?.checkedByHash).toBe(t0)
    } finally {
      s1.dispose?.()
    }

    const s2 = makeSession()
    try {
      const decls = parseProgram([
        `let M := use ${JSON.stringify(T05_TIER0)}`,
        `let P := use raw ${JSON.stringify(join(REPO, "lib", "prelude.disp"))}`,
        `checked := M.prelude_nat_le`,
        `raw_tree := P.nat_le`,
      ].join("\n"), rootPath, { session: s2 })
      const hit = getSessionProvenance(s2).find(p => p.label.includes("tier0_check.disp"))
      expect(hit).toBeDefined()
      expect(hit!.checkerHash).toBe(t05Hash)
      expect(hit!.tier).toBe("t0-grounded")
      expect(hit!.certChain).toEqual([t05Hash, t0])

      const get = (n: string) => (decls.find(d => d.kind === "Def" && d.name === n) as any).tree
      expect(s2.equal!(get("checked"), get("raw_tree"))).toBe(true)
    } finally {
      s2.dispose?.()
    }
  }, 300_000)
})
