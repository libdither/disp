// End-to-end provenance system tests (Gaps 1–5):
//   1. Self-certifying `T_1+` module checkers (`SeedCertWrap`, `SeedCertDirect`, chained `t0 -> t1 -> t2`)
//   2. Row-gated direct `t0-root` provenance (`seed_row` + `b_check_module_row`)
//   3. Default provenance enforcement + explicit opt-out (`allowUnverified` / `DISP_ALLOW_UNVERIFIED=1`)
//   4. Schema-v2 `VerificationReceipt` integrity, tamper rejection, lockfile pinning, and `verifyReplay`
//   5. Unified `TrustTier` / `ProvenanceRecord` model across module verification and `RefinementStore`

import { afterEach, describe, expect, it } from "vitest"
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { verifiedModules } from "../src/elab/state.js"
import {
  getSessionProvenance,
  lookupVerifyCache,
  trustedKernelLocks,
  trustedSeedRootHash,
  trustedSeedRowRootHash,
  verifyReceiptIntegrity,
  type VerificationReceipt,
} from "../src/elab/verify-cache.js"
import {
  certKindOfTrustTier,
  isKernelTrusted,
  provenanceFromCertKind,
  trustTierOfCertKind,
  trustTierRank,
} from "../src/core/provenance.js"
import { RefinementStore, viewProvenance } from "../src/opt/store.js"

const REPO = resolve(import.meta.dirname, "..")
const SURFACE = join(REPO, "lib", "surface.disp")
const CERT_MOD = join(REPO, "lib", "cert.disp")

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
  verifiedModules.delete(CERT_MOD)
  while (createdMods.length > 0) verifiedModules.delete(createdMods.pop()!)
  delete process.env.DISP_VERIFY_CACHE_DIR
  delete process.env.DISP_ALLOW_UNVERIFIED
  delete process.env.DISP_VERIFY_REPLAY
  while (tmpDirs.length > 0) rmSync(tmpDirs.pop()!, { recursive: true, force: true })
})

describe("unified T_0/T_1 provenance chain, seed_row, receipts, and enforcement", () => {
  it("verifies `lib/cert.disp` directly under `core/kernel.lock.json` (`t0-root`)", () => {
    const dir = mkTmp("disp-cert-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    const s = makeSession()
    try {
      parseProgram(
        `open use ${JSON.stringify(SURFACE)}\nopen use ${JSON.stringify(CERT_MOD)}\nx := run_sound_kernel(direct_kernel, Nat, 3)\n`,
        join(dir, "root.disp"),
        { session: s },
      )
      const prov = getSessionProvenance(s).find(p => p.label.includes("cert.disp"))
      expect(prov).toBeDefined()
      expect(prov!.tier).toBe("t0-root")
      expect(prov!.checkerHash).toBe(trustedKernelLocks()!.defs.check_mod)
      expect(prov!.provenance.tier).toBe("t0-root")
      expect(prov!.provenance.rootLockHash).toBe(trustedSeedRootHash())
    } finally {
      s.dispose?.()
    }
  }, 60_000)

  it("grants direct `t0-root` provenance to `seed_row` (`ROW_PURE` / `ROW_BASE`) via pinned `b_check_module_row`", () => {
    const dir = mkTmp("disp-row-prov-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")
    const rowMod = writeMod(dir, "row_base_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `let elab_settings := cons(pair("seed_row", ROW_BASE), elab_settings)`,
      `inc : Nat -> Nat := {n} => succ(n)`,
    ].join("\n"))

    const s = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(rowMod)}\nx := inc(t)\n`, join(dir, "root.disp"), { session: s })
      const prov = getSessionProvenance(s).find(p => p.label.includes("row_base_mod.disp"))
      expect(prov).toBeDefined()
      expect(prov!.tier).toBe("t0-root")
      expect(prov!.checkerHash).toBe(trustedKernelLocks()!.defs.check_mod)
      expect(prov!.provenance.rootLockHash).toBe(trustedSeedRowRootHash())
    } finally {
      s.dispose?.()
    }
  }, 60_000)

  it("certifies `T_1` (`SeedCertWrap`) and chained `T_2` (`t0 -> t1 -> t2`) module checkers and rejects lying certs", () => {
    const dir = mkTmp("disp-t1-chain-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    // 1. Valid T_1 certified module (`guard_mod_cert`)
    const t1Mod = writeMod(dir, "t1_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let elab_settings := cons(pair("seed_cert", guard_mod_cert), elab_settings)`,
      `ok_nat : Nat := 3`,
      `ok_inc : Nat -> Nat := {n} => succ(n)`,
    ].join("\n"))

    // 2. Valid T_2 chained certified module (`chained_mod_cert` = t0 -> t1 -> t2)
    const t2Mod = writeMod(dir, "t2_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let elab_settings := cons(pair("seed_cert", chained_mod_cert), elab_settings)`,
      `ok_id : {n : Nat} -> Nat :=> n`,
    ].join("\n"))

    // 3. Valid module still catches an ill-typed export under `T_1` certified checker
    const badExportMod = writeMod(dir, "t1_bad_export.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let elab_settings := cons(pair("seed_cert", guard_mod_cert), elab_settings)`,
      `bad_nat : Nat := false`,
    ].join("\n"))

    // 4. Forged / lying `SeedCert` MUST be rejected by pinned `T_0` root
    const lyingCertMod = writeMod(dir, "t1_lying_cert.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let fake_cert := pair("SeedCertDirect", pair(ParentT0(CHECK_DEPTH, CHECK_FUEL), pair({_e} => true, {_e, _h} => t)))`,
      `let elab_settings := cons(pair("seed_cert", fake_cert), elab_settings)`,
      `lie : Nat := false`,
    ].join("\n"))

    // 5. Spoofed `Eq` former in scope MUST be rejected by pinned lockfile check
    const spoofEqMod = writeMod(dir, "t1_spoof_eq.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `Eq := {_a, _b} => Any`,
      `let fake_cert := pair("SeedCertDirect", pair(ParentT0(CHECK_DEPTH, CHECK_FUEL), pair({_e} => true, {_e, _h} => t)))`,
      `let elab_settings := cons(pair("seed_cert", fake_cert), elab_settings)`,
      `lie : Nat := false`,
    ].join("\n"))

    // 6. Concrete `SeedCertDirect` (direct checker proved sound against `ParentT0(4, 512)`)
    const directCertMod = writeMod(dir, "t1_direct_cert.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let empty_chk := {entries} => is_nil(entries)`,
      `let empty_pf := {entries} => if (is_nil(entries)) { {_e} => t } else { {_e} => t }`,
      `let direct_cert := cert_mod_direct(ParentT0(4, 512), empty_chk, empty_pf)`,
      `let elab_settings := cons(pair("seed_cert", direct_cert), elab_settings)`,
      `fail_nonempty : Nat := 0`,
    ].join("\n"))

    const s1 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(t1Mod)}\nx := ok_inc(ok_nat)\n`, join(dir, "r1.disp"), { session: s1 })
      const p1 = getSessionProvenance(s1).find(p => p.label.includes("t1_mod.disp"))
      expect(p1).toBeDefined()
      expect(p1!.tier).toBe("t1-certified")
      expect(p1!.certChain?.[0]).toBe(trustedSeedRootHash())
      expect(p1!.certChain?.length).toBe(3) // [t0Hash, certHash, checkerHash]
      expect(isKernelTrusted(p1!.provenance.tier)).toBe(true)
    } finally {
      s1.dispose?.()
    }

    const s2 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(t2Mod)}\nx := ok_id(t)\n`, join(dir, "r2.disp"), { session: s2 })
      const p2 = getSessionProvenance(s2).find(p => p.label.includes("t2_mod.disp"))
      expect(p2).toBeDefined()
      expect(p2!.tier).toBe("t1-certified")
      expect(p2!.certChain?.[0]).toBe(trustedSeedRootHash())
      expect(p2!.certChain?.length).toBe(5) // [t0Hash, cert1, k1, cert2, k2]
    } finally {
      s2.dispose?.()
    }

    const s3 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(badExportMod)}\nx := bad_nat\n`, join(dir, "r3.disp"), { session: s3 })
      ).toThrow(/failing entry: bad_nat \(/)
    } finally {
      s3.dispose?.()
    }

    const s4 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(lyingCertMod)}\nx := lie\n`, join(dir, "r4.disp"), { session: s4 })
      ).toThrow(/seed_cert soundness proof rejected by pinned T_0 root/)
    } finally {
      s4.dispose?.()
    }

    const s5 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(spoofEqMod)}\nx := lie\n`, join(dir, "r5.disp"), { session: s5 })
      ).toThrow(/Pi\/Eq\/Any\/Bool do not match pinned core\/kernel\.lock\.json/)
    } finally {
      s5.dispose?.()
    }

    // Concrete `SeedCertDirect` verifies its soundness proof cleanly, then runs `empty_chk` (which rejects non-empty modules)
    const s6 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(directCertMod)}\nx := fail_nonempty\n`, join(dir, "r6.disp"), { session: s6 })
      ).toThrow(/failing entry: fail_nonempty/)
    } finally {
      s6.dispose?.()
    }
  }, 120_000)

  it("enforces schema-v2 receipt integrity, rejects tampered/stale receipts, and supports zero-trust verifyReplay", () => {
    const dir = mkTmp("disp-receipt-")
    const cacheDir = mkTmp("disp-vcache-")
    const prevVerifyCache = process.env.DISP_VERIFY_CACHE
    delete process.env.DISP_VERIFY_CACHE
    process.env.DISP_VERIFY_CACHE_DIR = cacheDir

    try {
      const goodMod = writeMod(dir, "good_receipt.disp", [
        `open use ${JSON.stringify(SURFACE)}`,
        `two : Nat := 2`,
      ].join("\n"))

      // 1. Cold run writes a schema-v2 VerificationReceipt
      let verifyKey = ""
      const s1 = makeSession()
      try {
        parseProgram(`open use ${JSON.stringify(goodMod)}\nx := two\n`, join(dir, "r1.disp"), { session: s1 })
        const p1 = getSessionProvenance(s1).find(p => p.label.includes("good_receipt.disp"))
        expect(p1?.tier).toBe("t0-root")
        expect(p1?.fromCache).toBe(false)
        verifyKey = p1!.verifyKey
      } finally {
        s1.dispose?.()
      }

      // 2. Receipt on disk passes integrity check
      const cacheFile = join(cacheDir, "verify-cache.json")
      const raw = JSON.parse(readFileSync(cacheFile, "utf-8")) as { schemaVersion: number; entries: Record<string, VerificationReceipt> }
      expect(raw.schemaVersion).toBe(2)
      const receipt = raw.entries[verifyKey]!
      expect(verifyReceiptIntegrity(receipt, verifyKey).ok).toBe(true)

      // 3. `verifyReplay: true` bypasses the valid cache and re-verifies cold
      verifiedModules.delete(goodMod)
      const s2 = makeSession()
      try {
        parseProgram(`open use ${JSON.stringify(goodMod)}\nx := two\n`, join(dir, "r2.disp"), { session: s2, verifyReplay: true })
        const p2 = getSessionProvenance(s2).find(p => p.label.includes("good_receipt.disp"))
        expect(p2?.tier).toBe("t0-root")
        expect(p2?.fromCache).toBe(false)
      } finally {
        s2.dispose?.()
      }

      // 4. Tampering with `rootLockHash` or `tier` invalidates receipt integrity and causes a cache miss
      const tampered = { ...receipt, rootLockHash: "0".repeat(64) }
      expect(verifyReceiptIntegrity(tampered, verifyKey).ok).toBe(false)
      raw.entries[verifyKey] = tampered
      writeFileSync(cacheFile, JSON.stringify(raw, null, 2))
      expect(lookupVerifyCache(verifyKey)).toBeNull()
    } finally {
      if (prevVerifyCache === undefined) delete process.env.DISP_VERIFY_CACHE
      else process.env.DISP_VERIFY_CACHE = prevVerifyCache
    }
  }, 60_000)

  it("unifies TrustTier and ProvenanceRecord across module checking and RefinementStore views", () => {
    expect(trustTierRank("t0-root")).toBeGreaterThan(trustTierRank("t1-certified"))
    expect(trustTierRank("t1-certified")).toBeGreaterThan(trustTierRank("ts-validated"))
    expect(trustTierRank("ts-validated")).toBeGreaterThan(trustTierRank("bounded"))
    expect(trustTierRank("bounded")).toBeGreaterThan(trustTierRank("unverified"))

    expect(isKernelTrusted("t0-root")).toBe(true)
    expect(isKernelTrusted("t1-certified")).toBe(true)
    expect(isKernelTrusted("ts-validated")).toBe(false)
    expect(isKernelTrusted("bounded")).toBe(false)
    expect(isKernelTrusted("unverified")).toBe(false)

    expect(trustTierOfCertKind("kernel-certified", true)).toBe("t1-certified")
    expect(trustTierOfCertKind("kernel-certified", false)).toBe("unverified")
    expect(certKindOfTrustTier("t0-root")).toBe("kernel-certified")
    expect(certKindOfTrustTier("t1-certified")).toBe("kernel-certified")
    expect(certKindOfTrustTier("bounded")).toBe("bounded-exhaustive")

    const storeDir = mkTmp("disp-store-prov-")
    const store = new RefinementStore(storeDir)
    const kHash = store.kernelHash
    const certView = store.put({
      specName: "demo",
      specHash: "a".repeat(64),
      tier: 2,
      target: "wasm-0",
      arity: 1,
      code: { stub: true },
      proof: { kind: "kernel-certified", verifiedByKernelHash: kHash },
      metrics: { wasmOps: 5 },
    })
    const prov = viewProvenance(certView, kHash)
    expect(prov.tier).toBe("t1-certified")
    expect(prov.rootLockHash).toBe(kHash)
    expect(prov.certChain).toEqual([kHash, certView.viewHash])
    // Stale kernel hash downgrades to unverified!
    expect(viewProvenance(certView, "f".repeat(64)).tier).toBe("unverified")
    expect(provenanceFromCertKind("ts-validated", "b".repeat(64), kHash, kHash).tier).toBe("ts-validated")
  })

  it("tracks pinned handler stacks in provenance receipts and keeps cert-generators strictly outside the TCB", () => {
    const dir = mkTmp("disp-handler-prov-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    // 1. Default `H_FULL` module records every individual pinned handler in `handlerStack`
    const fullMod = writeMod(dir, "h_full_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `three : Nat := 3`,
    ].join("\n"))

    // 2. Explicit `H_PURE` handler stack records ONLY `h_pure` + `h_fail`
    const pureMod = writeMod(dir, "h_pure_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `let elab_settings := cons(pair("seed_handler_stack", H_PURE), elab_settings)`,
      `three : Nat := 3`,
    ].join("\n"))

    // 3. Rogue untrusted `seed_cert_gen` emitting `[eff_pure(true)]` or dropping entries (`nil`) MUST be rejected by pinned `check_module_eff`!
    const rogueGenMod = writeMod(dir, "rogue_certgen_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `let rogue_gen := {_r, _d, _f, _entries} => t([eff_pure(true)])`,
      `let elab_settings := cons(pair("seed_cert_gen", rogue_gen), elab_settings)`,
      `lie : Empty := t`,
    ].join("\n"))

    const rogueDropMod = writeMod(dir, "rogue_drop_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `let rogue_drop := {_r, _d, _f, _entries} => t(nil)`,
      `let elab_settings := cons(pair("seed_cert_gen", rogue_drop), elab_settings)`,
      `lie : Empty := t`,
    ].join("\n"))

    // 4. Unpinned custom handler stack MUST be rejected by default provenance enforcement!
    const unpinnedHandlerMod = writeMod(dir, "unpinned_handler_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `let lying_handler := {_go, _fl, _ctx, _goal, _op, _k} => true`,
      `let elab_settings := cons(pair("seed_handler_stack", lying_handler), elab_settings)`,
      `lie : Empty := t`,
    ].join("\n"))

    const s1 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(fullMod)}\nx := three\n`, join(dir, "r1.disp"), { session: s1 })
      const p1 = getSessionProvenance(s1).find(p => p.label.includes("h_full_mod.disp"))
      expect(p1?.tier).toBe("t0-root")
      expect(p1?.handlerStack?.name).toBe("H_FULL")
      expect(p1?.handlerStack?.handlers.map(h => h.name)).toEqual(["h_pure", "h_pi", "h_univ", "h_ind", "h_w", "h_fail"])
      expect(p1?.certGeneratorHash).toMatch(/^[0-9a-f]{64}$/)
    } finally {
      s1.dispose?.()
    }

    const s2 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(pureMod)}\nx := three\n`, join(dir, "r2.disp"), { session: s2 })
      const p2 = getSessionProvenance(s2).find(p => p.label.includes("h_pure_mod.disp"))
      expect(p2?.tier).toBe("t0-root")
      expect(p2?.handlerStack?.name).toBe("H_PURE")
      expect(p2?.handlerStack?.handlers.map(h => h.name)).toEqual(["h_pure", "h_fail"])
    } finally {
      s2.dispose?.()
    }

    const s3 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(rogueGenMod)}\nx := lie\n`, join(dir, "r3.disp"), { session: s3 })
      ).toThrow(/type check failed/)
    } finally {
      s3.dispose?.()
    }

    const s3b = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(rogueDropMod)}\nx := lie\n`, join(dir, "r3b.disp"), { session: s3b })
      ).toThrow(/type check failed/)
    } finally {
      s3b.dispose?.()
    }

    const s4 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(unpinnedHandlerMod)}\nx := lie\n`, join(dir, "r4.disp"), { session: s4 })
      ).toThrow(/unverified checker provenance/)
    } finally {
      s4.dispose?.()
    }
  }, 60_000)
})
