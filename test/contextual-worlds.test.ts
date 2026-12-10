// Integration tests for predicate-defined Contextual Type Universes:
//   - Direct `type_world` enforcement (`t0-root`) via `lib/worlds/{data,level0,pure,metered}.disp`
//   - `T_1` certified world module checkers (`t1-certified`) via `lib/cert.disp` (`cert_world`)
//   - `lib/typeset.disp` `WORLD` and `CERT` parameterization
//   - Dependent propositional worlds (`InDataWorld`, `InPureWorld`) rejecting forbidden branches
//   - Forged world certificate rejection under pinned `T_0`

import { afterAll, beforeAll, describe, expect, it } from "vitest"
import { mkdtempSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { getSessionProvenance } from "../src/elab/verify-cache.js"

const REPO = resolve(import.meta.dirname, "..")
const LIB = join(REPO, "lib")
const SURFACE = join(LIB, "surface.disp")
const OPTION = join(LIB, "option.disp")
const WORLDS = join(LIB, "worlds.disp")
const CERT = join(LIB, "cert.disp")
const RESOURCES = join(LIB, "resources.disp")
const TYPESET = join(LIB, "typeset.disp")
const DATA_WORLD = join(LIB, "worlds", "data.disp")
const LEVEL0_WORLD = join(LIB, "worlds", "level0.disp")
const PURE_WORLD = join(LIB, "worlds", "pure.disp")
const METERED_WORLD = join(LIB, "worlds", "metered.disp")
const SIERP_WORLD = join(LIB, "worlds", "sierpinski.disp")

const tmpDirs: string[] = []
function mkTmp(prefix: string): string {
  const dir = mkdtempSync(join(tmpdir(), prefix))
  tmpDirs.push(dir)
  return dir
}

function makeSession(): Session<Tree> {
  return getBackend(process.env.DISP_EVALUATOR ?? defaultBackendName).createSession() as unknown as Session<Tree>
}

let sharedCacheDir = ""
beforeAll(() => {
  sharedCacheDir = mkTmp("disp-ctx-vcache-")
  process.env.DISP_VERIFY_CACHE_DIR = sharedCacheDir
})

afterAll(() => {
  delete process.env.DISP_VERIFY_CACHE_DIR
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("predicate-defined contextual type universes", () => {
  it("enforces DataWorld, Level0World, PureWorld, and MeteredWorld overlays under t0-root", () => {
    const dir = mkTmp("disp-ctx-worlds-")

    // 1. DataWorld accepts data and rejects functions (`Nat -> Nat`)
    const goodData = join(dir, "good_data.disp")
    writeFileSync(goodData, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(DATA_WORLD)}`,
      `n : Nat := 7`,
      `p : Pair(Nat, Bool) := pair(3, true)`,
    ].join("\n"))

    const badData = join(dir, "bad_data.disp")
    writeFileSync(badData, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(DATA_WORLD)}`,
      `bad_fn : Nat -> Nat := {x} => x`,
    ].join("\n"))

    // 2. PureWorld accepts total functions and rejects PartialFn & Universe
    const goodPure = join(dir, "good_pure.disp")
    writeFileSync(goodPure, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(PURE_WORLD)}`,
      `flip : Bool -> Bool := {b} => if (b) { false } else { true }`,
    ].join("\n"))

    const badPurePartial = join(dir, "bad_pure_partial.disp")
    writeFileSync(badPurePartial, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(PURE_WORLD)}`,
      `pfn : PartialFn(Nat, Nat) := {_fl, n} => pair(true, n)`,
    ].join("\n"))

    // 3. Level0World rejects Universe (`Type_0`)
    const badLevel0 = join(dir, "bad_level0.disp")
    writeFileSync(badLevel0, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(LEVEL0_WORLD)}`,
      `ty : Type_0 := Nat`,
    ].join("\n"))

    // 4. MeteredWorld accepts BoundedFn and rejects bare functions (`Nat -> Nat`)
    const goodMetered = join(dir, "good_metered.disp")
    writeFileSync(goodMetered, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(RESOURCES)}`,
      `open use ${JSON.stringify(METERED_WORLD)}`,
      `step_id : BoundedFn(Nat, Nat, 1) := {n} => pair(n, 1)`,
    ].join("\n"))

    const badMetered = join(dir, "bad_metered.disp")
    writeFileSync(badMetered, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(RESOURCES)}`,
      `open use ${JSON.stringify(METERED_WORLD)}`,
      `unmetered : Nat -> Nat := {n} => n`,
    ].join("\n"))

    const s = makeSession()
    try {
      parseProgram([
        `open use ${JSON.stringify(SURFACE)}`,
        `open use ${JSON.stringify(goodData)}`,
        `open use ${JSON.stringify(goodPure)}`,
        `open use ${JSON.stringify(goodMetered)}`,
        `test n = 7`,
        `test flip(true) = false`,
        `test step_id(4).fst = 4`,
      ].join("\n"), join(dir, "root_ok.disp"), { session: s })

      const provs = getSessionProvenance(s)
      expect(provs.find(p => p.label.includes("good_data.disp"))?.tier).toBe("t0-root")
      expect(provs.find(p => p.label.includes("good_pure.disp"))?.tier).toBe("t0-root")
      expect(provs.find(p => p.label.includes("good_metered.disp"))?.tier).toBe("t0-root")

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badData)}\nx := bad_fn\n`, join(dir, "r1.disp"), { session: s })
      ).toThrow(/failing entry: bad_fn \(type\)/)

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badPurePartial)}\nx := pfn\n`, join(dir, "r2.disp"), { session: s })
      ).toThrow(/failing entry: pfn \(type\)/)

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badLevel0)}\nx := ty\n`, join(dir, "r3.disp"), { session: s })
      ).toThrow(/failing entry: ty \(type\)/)

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badMetered)}\nx := unmetered\n`, join(dir, "r4.disp"), { session: s })
      ).toThrow(/failing entry: unmetered \(type\)/)
    } finally {
      s.dispose?.()
    }
  }, 120_000)

  it("validates T_1 certified world checkers (cert_world) under pinned T_0 with t1-certified provenance", () => {
    const dir = mkTmp("disp-t1-world-")

    // Valid module checked by `World.data_cert` (`t1-certified`)
    const okT1 = join(dir, "t1_data_ok.disp")
    writeFileSync(okT1, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(WORLDS)}`,
      `let elab_settings := cons(pair("seed_cert", World.data_cert), elab_settings)`,
      `seven : Nat := 7`,
    ].join("\n"))

    // Forbidden entry rejected by `World.data_cert`
    const badT1 = join(dir, "t1_data_bad.disp")
    writeFileSync(badT1, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(WORLDS)}`,
      `let elab_settings := cons(pair("seed_cert", World.data_cert), elab_settings)`,
      `bad_fn : Nat -> Nat := {n} => n`,
    ].join("\n"))

    // Custom composed world `World.cert(World.intersect(World.level0, World.data))`
    const okComposed = join(dir, "t1_composed_ok.disp")
    writeFileSync(okComposed, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT)}`,
      `open use ${JSON.stringify(WORLDS)}`,
      `let elab_settings := cons(pair("seed_cert", World.cert(World.intersect(World.level0, World.data))), elab_settings)`,
      `pair_val : Pair(Nat, Bool) := pair(3, true)`,
    ].join("\n"))

    // Forged world cert (soundness proof is bogus) MUST be rejected by pinned T_0
    const forgedWorld = join(dir, "t1_forged_world.disp")
    writeFileSync(forgedWorld, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT)}`,
      `let lie_wrap := {_P, _entries} => true`,
      `let fake_cert := pair("SeedCertWrap", pair(ParentT0(CHECK_DEPTH, CHECK_FUEL), pair(lie_wrap, {_P, _e, _h} => qed)))`,
      `let elab_settings := cons(pair("seed_cert", fake_cert), elab_settings)`,
      `lie : Nat := false`,
    ].join("\n"))

    // Parameterized `lib/typeset.disp` with `WORLD := Some(DataWorld)`
    const paramMod = join(dir, "typeset_world_mod.disp")
    writeFileSync(paramMod, [
      `open given K : K.Any := use raw ${JSON.stringify(TYPESET)} {}`,
      `flag : Bool := true`,
    ].join("\n"))

    const s = makeSession()
    try {
      parseProgram([
        `open use ${JSON.stringify(SURFACE)}`,
        `open use ${JSON.stringify(OPTION)}`,
        `open use ${JSON.stringify(WORLDS)}`,
        `open use ${JSON.stringify(okT1)}`,
        `open use ${JSON.stringify(okComposed)}`,
        `let dw_k := use raw ${JSON.stringify(TYPESET)} { WORLD := Some(World.data) }`,
        `open use ${JSON.stringify(paramMod)} { K := dw_k }`,
        `test seven = 7`,
        `test pair_val.fst = 3`,
        `test flag = true`,
      ].join("\n"), join(dir, "root_t1.disp"), { session: s })

      const provs = getSessionProvenance(s)
      expect(provs.find(p => p.label.includes("t1_data_ok.disp"))?.tier).toBe("t1-certified")
      expect(provs.find(p => p.label.includes("t1_composed_ok.disp"))?.tier).toBe("t1-certified")
      expect(provs.find(p => p.label.includes("typeset_world_mod.disp"))?.tier).toBe("t0-root")

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badT1)}\nx := bad_fn\n`, join(dir, "r_bad_t1.disp"), { session: s })
      ).toThrow(/failing entry: bad_fn/)

      expect(() =>
        parseProgram(`open use ${JSON.stringify(forgedWorld)}\nx := lie\n`, join(dir, "r_forged.disp"), { session: s })
      ).toThrow(/seed_cert soundness proof rejected by pinned T_0 root/)
    } finally {
      s.dispose?.()
    }
  }, 120_000)

  it("symbolically rejects forbidden branches in dependent propositional worlds (World.in_data)", () => {
    const dir = mkTmp("disp-dep-world-")

    const badDep = join(dir, "bad_dep_world.disp")
    writeFileSync(badDep, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(WORLDS)}`,
      `bad : World.in_data(Sigma(Bool, {b} => if (b) { Nat } else { Nat -> Nat })) := pair(unit, {b} => if (b) { unit } else { unit })`,
    ].join("\n"))

    const s = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(badDep)}\nx := bad\n`, join(dir, "r_dep.disp"), { session: s })
      ).toThrow(/failing entry: bad/)
    } finally {
      s.dispose?.()
    }
  }, 60_000)

  it("enforces the Sierpinski presheaf contextual world (lib/worlds/sierpinski.disp) under t0-root", () => {
    const dir = mkTmp("disp-sierp-world-")

    // Positive: data, Sierpinski presheaves, and security-respecting morphisms `Arr(X, Y)` all pass
    const goodSierp = join(dir, "good_sierp.disp")
    writeFileSync(goodSierp, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(SIERP_WORLD)}`,
      `pub_val : Nat := 7`,
      `pub_nat : Obj := Pub(Nat)`,
      `sec_bool : Obj := Sec(Bool)`,
      `paired : Obj := Prod(Pub(Nat), Sec(Bool))`,
      `promote_nat : Arr(Pub(Nat), Sec(Nat)) := promote(Nat)`,
      `inc_pub : Arr(Pub(Nat), Pub(Nat)) := pub_map(Nat, Nat, {n} => succ(n))`,
      `inc_then_promote : Arr(Pub(Nat), Sec(Nat)) := arr_comp(Pub(Nat), Pub(Nat), Sec(Nat), promote(Nat), inc_pub)`,
      `flip_sec : Arr(Sec(Bool), Sec(Bool)) := secret_map(Bool, Bool, {b} => if (b) { false } else { true })`,
      `erased_proj : Arr(Prod(Pub(Nat), Sec(Bool)), Pub(Nat)) := erase_to_runtime(Nat, Bool)`,
    ].join("\n"))

    // Negative 1: raw unguarded function (`Bool -> Bool`) MUST be rejected
    const badRawFn = join(dir, "bad_sierp_raw_fn.disp")
    writeFileSync(badRawFn, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(SIERP_WORLD)}`,
      `leak_bypass : Bool -> Bool := {b} => b`,
    ].join("\n"))

    // Negative 2: `PartialFn` MUST be rejected
    const badPartial = join(dir, "bad_sierp_partial.disp")
    writeFileSync(badPartial, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(SIERP_WORLD)}`,
      `pfn : PartialFn(Nat, Nat) := {_fl, n} => pair(true, n)`,
    ].join("\n"))

    // Negative 3: `Type_0` universe escape MUST be rejected
    const badUniv = join(dir, "bad_sierp_univ.disp")
    writeFileSync(badUniv, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(SIERP_WORLD)}`,
      `ty : Type_0 := Nat`,
    ].join("\n"))

    // Negative 4: forged `Sigma(Bool -> Bool, K(Unit))` (not a Sierpinski morphism/presheaf) MUST be rejected
    const badFakeSigma = join(dir, "bad_sierp_fake_sigma.disp")
    writeFileSync(badFakeSigma, [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(SIERP_WORLD)}`,
      `fake : Sigma(Bool -> Bool, {_f} => Unit) := pair({b} => b, unit)`,
    ].join("\n"))

    const s = makeSession()
    try {
      parseProgram([
        `open use ${JSON.stringify(SURFACE)}`,
        `open use ${JSON.stringify(SIERP_WORLD)}`,
        `open use ${JSON.stringify(goodSierp)}`,
        `test pub_val = 7`,
        `test run_public(Pub(Nat), Pub(Nat), inc_pub, 4) = 5`,
        `test inc_then_promote.fst(true, 4) = 5`,
        `test inc_then_promote.fst(false, 4) = unit`,
        `test flip_sec.fst(true, true) = false`,
        `test flip_sec.fst(false, unit) = unit`,
        `test run_public(Prod(Pub(Nat), Sec(Bool)), Pub(Nat), erased_proj, pair(9, unit)) = 9`,
      ].join("\n"), join(dir, "root_sierp_ok.disp"), { session: s })

      const provs = getSessionProvenance(s)
      expect(provs.find(p => p.label.includes("good_sierp.disp"))?.tier).toBe("t0-root")

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badRawFn)}\nx := leak_bypass\n`, join(dir, "r_raw.disp"), { session: s })
      ).toThrow(/failing entry: leak_bypass \(type\)/)

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badPartial)}\nx := pfn\n`, join(dir, "r_part.disp"), { session: s })
      ).toThrow(/failing entry: pfn \(type\)/)

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badUniv)}\nx := ty\n`, join(dir, "r_univ.disp"), { session: s })
      ).toThrow(/failing entry: ty \(type\)/)

      expect(() =>
        parseProgram(`open use ${JSON.stringify(badFakeSigma)}\nx := fake\n`, join(dir, "r_fake.disp"), { session: s })
      ).toThrow(/failing entry: fake \(type\)/)
    } finally {
      s.dispose?.()
    }
  }, 240_000)
})
