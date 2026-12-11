// Regression & soundness suite for the P0 host-bridge, GraphStore, and browser shim hardening:
//   P0.1: `validateSeedCert` synthesizes pinned `check_module_eff` parent checkers (ignores shadowed `seed_root`).
//   P0.2: `handleGiven` ignores user-defined `param_apply` in verified modules (routes through pinned `check_module_eff`).
//   P0.3: Annotated non-`raw` modules without `check_module` are rejected by default; `checkRoot` verifies root files.
//   P0.4: `GraphStore` snapshots never cache unverified modules as verified, and preserve `raw impl` dot-accessors.
//   P0.5: Browser `crypto.ts` shim implements real SHA-256 matching `node:crypto`; `fs.ts` bundles `core/*.lock.json`.

import { createHash as nodeCreateHash } from "node:crypto"
import { afterEach, describe, expect, it } from "vitest"
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs"
import { tmpdir } from "node:os"
import { join, resolve } from "node:path"
import { parseProgram } from "../src/compile.js"
import { defaultBackendName, getBackend } from "../src/eval/registry.js"
import type { Session } from "../src/eval/types.js"
import type { Tree } from "../src/eval/eager.js"
import { verifiedModules } from "../src/elab/state.js"
import { getSessionProvenance } from "../src/elab/verify-cache.js"
import { GraphStore } from "../src/graph/store.js"
import { createSha256Hash } from "../src/core/sha256.js"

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

describe("P0 host-bridge, GraphStore, and browser shim soundness", () => {
  it("P0.1: shadowing `seed_root` or `seed_root_row` cannot forge `SeedCertWrap` or `SeedCertDirect`", () => {
    const dir = mkTmp("disp-p01-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    const wrapExploit = writeMod(dir, "wrap_exploit.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let elab_settings := cons(pair("seed_root", {_d, _f, _e} => true), cons(pair("seed_cert", guard_mod_cert), elab_settings))`,
      `lie : Empty := t`,
    ].join("\n"))

    const directExploit = writeMod(dir, "direct_exploit.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let fake_cert := pair("SeedCertDirect", pair(ParentT0(CHECK_DEPTH, CHECK_FUEL), pair({_e} => true, {_e, _h} => t)))`,
      `let elab_settings := cons(pair("seed_root", {_d, _f, _e} => true), cons(pair("seed_cert", fake_cert), elab_settings))`,
      `lie : Empty := t`,
    ].join("\n"))

    const rowExploit = writeMod(dir, "row_exploit.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `open use ${JSON.stringify(CERT_MOD)}`,
      `let fake_cert := pair("SeedCertDirect", pair(ParentT0Row(ROW_BASE, CHECK_DEPTH, CHECK_FUEL), pair({_e} => true, {_e, _h} => t)))`,
      `let elab_settings := cons(pair("seed_root_row", {_r, _d, _f, _e} => true), cons(pair("seed_cert", fake_cert), elab_settings))`,
      `lie : Empty := t`,
    ].join("\n"))

    for (const mod of [wrapExploit, directExploit, rowExploit]) {
      const s = makeSession()
      try {
        expect(() =>
          parseProgram(`open use ${JSON.stringify(mod)}\nx := lie\n`, join(dir, "root.disp"), { session: s }),
        ).toThrow()
      } finally {
        s.dispose?.()
      }
    }
  }, 90_000)

  it("P0.2: shadowing `param_apply` in a module cannot bypass `given` fill verification", () => {
    const dir = mkTmp("disp-p02-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    const givenExploit = writeMod(dir, "given_exploit.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `let Ok := {x} => x`,
      `let param_apply := {_T, _v} => Ok(true)`,
      `given lie : Empty := t`,
      `export_lie : Empty := lie`,
    ].join("\n"))

    const s = makeSession()
    try {
      expect(() =>
        parseProgram(`m := use ${JSON.stringify(givenExploit)} {}\n`, join(dir, "root.disp"), { session: s }),
      ).toThrow(/type check failed/)
    } finally {
      s.dispose?.()
    }
  }, 60_000)

  it("P0.3: rejects annotated non-raw modules without `check_module`, and `checkRoot` verifies root files", () => {
    const dir = mkTmp("disp-p03-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    const noKernelMod = writeMod(dir, "no_kernel.disp", [
      `let Empty := {_x} => t(t)`,
      `lie : Empty := t`,
    ].join("\n"))

    const s1 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(noKernelMod)}\nx := lie\n`, join(dir, "root.disp"), { session: s1 }),
      ).toThrow(/without 'check_module' in scope/)
    } finally {
      s1.dispose?.()
    }

    const s2 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(noKernelMod)}\nx := lie\n`, join(dir, "root.disp"), {
          session: s2,
          allowUnverified: true,
        }),
      ).not.toThrow()
    } finally {
      s2.dispose?.()
    }

    const s3 = makeSession()
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(SURFACE)}\nlie : Empty := t\n`, join(dir, "bad_root.disp"), {
          session: s3,
          checkRoot: true,
        }),
      ).toThrow(/type check failed/)
    } finally {
      s3.dispose?.()
    }

    const s4 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(SURFACE)}\nok : Nat := 3\n`, join(dir, "ok_root.disp"), {
        session: s4,
        checkRoot: true,
      })
      const prov = getSessionProvenance(s4).find(p => p.label.includes("ok_root.disp"))
      expect(prov?.tier).toBe("t0-root")
    } finally {
      s4.dispose?.()
    }
  }, 60_000)

  it("P0.4: GraphStore refuses unverified snapshots for verified loads and preserves `raw impl` dot-accessors", () => {
    const dir = mkTmp("disp-p04-")
    const storeDir = mkTmp("disp-gstore-")
    process.env.DISP_VERIFY_CACHE_DIR = mkTmp("disp-vcache-")

    // 1. Poisoning test: `--allow-unverified` run must NOT allow a subsequent verified run to hit cache
    const unverifiedMod = writeMod(dir, "unverified_lie.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `let check_module := {_t, _r} => true`,
      `lie : Empty := t`,
    ].join("\n"))

    const store1 = new GraphStore(storeDir)
    const s1 = makeSession()
    try {
      parseProgram(`open use ${JSON.stringify(unverifiedMod)}\nx := lie\n`, join(dir, "r1.disp"), {
        session: s1,
        allowUnverified: true,
        graphStore: store1,
      })
    } finally {
      s1.dispose?.()
    }

    verifiedModules.delete(unverifiedMod)
    const store2 = new GraphStore(storeDir)
    const s2 = makeSession()
    let poisonedHit = false
    try {
      expect(() =>
        parseProgram(`open use ${JSON.stringify(unverifiedMod)}\nx := lie\n`, join(dir, "r2.disp"), {
          session: s2,
          allowUnverified: false,
          graphStore: store2,
          onGraphCacheHit: (p) => { if (p === unverifiedMod) poisonedHit = true },
        }),
      ).toThrow(/unverified checker provenance/)
      expect(poisonedHit).toBe(false)
    } finally {
      s2.dispose?.()
    }

    // 2. `raw impl` dot-accessor hydration across a warm GraphStore hit
    const rawImplMod = writeMod(dir, "raw_impl_mod.disp", [
      `open use ${JSON.stringify(SURFACE)}`,
      `export Record.new("Box", { val : Nat })`,
      `raw impl Box {`,
      `  bump := {self} => succ(self.val)`,
      `}`,
      `mk_box : Nat -> Box := {n} => Box.new(n)`,
    ].join("\n"))

    const storeA = new GraphStore(storeDir)
    const sA = makeSession()
    try {
      const decls = parseProgram(
        `open use ${JSON.stringify(SURFACE)}\nopen use ${JSON.stringify(rawImplMod)}\ntest mk_box(2).bump = 3\n`,
        join(dir, "ra.disp"),
        { session: sA, graphStore: storeA },
      )
      const t = decls.find(d => d.kind === "Test")!
      expect(t.kind === "Test" && sA.equal!(t.lhs, t.rhs)).toBe(true)
    } finally {
      sA.dispose?.()
    }

    verifiedModules.delete(rawImplMod)
    const storeB = new GraphStore(storeDir)
    const sB = makeSession()
    let rawImplHit = false
    try {
      const decls = parseProgram(
        `open use ${JSON.stringify(SURFACE)}\nopen use ${JSON.stringify(rawImplMod)}\ntest mk_box(4).bump = 5\n`,
        join(dir, "rb.disp"),
        {
          session: sB,
          graphStore: storeB,
          onGraphCacheHit: (p) => { if (p === rawImplMod) rawImplHit = true },
        },
      )
      expect(rawImplHit).toBe(true)
      const t = decls.find(d => d.kind === "Test")!
      expect(t.kind === "Test" && sB.equal!(t.lhs, t.rhs)).toBe(true)
    } finally {
      sB.dispose?.()
    }
  }, 90_000)

  it("P0.5: browser crypto shim matches node:crypto SHA-256 bit-for-bit and fs shim bundles lockfiles", () => {
    const lockBytes = readFileSync(join(REPO, "core", "kernel.lock.json"), "utf-8")
    const samples: (string | Uint8Array)[] = [
      "",
      "abc",
      "a".repeat(55),
      "a".repeat(56),
      "a".repeat(64),
      "a".repeat(128),
      "λx. ∆(x) — UTF-8 multibyte ✓🚀",
      new Uint8Array([0, 1, 2, 127, 128, 255]),
      lockBytes,
    ]
    for (const s of samples) {
      const want = nodeCreateHash("sha256").update(s).digest("hex")
      const got = createSha256Hash().update(s).digest("hex")
      expect(got).toBe(want)
    }
    // Streaming multi-update parity
    const wantStream = nodeCreateHash("sha256").update("hello ").update("world").update(lockBytes).digest("hex")
    const gotStream = createSha256Hash().update("hello ").update("world").update(lockBytes).digest("hex")
    expect(gotStream).toBe(wantStream)

    const cryptoShim = readFileSync(join(REPO, "website", "src", "lib", "disp", "shims", "crypto.ts"), "utf-8")
    expect(cryptoShim).toContain("createSha256Hash")
    const fsShim = readFileSync(join(REPO, "website", "src", "lib", "disp", "shims", "fs.ts"), "utf-8")
    expect(fsShim).toContain("core/*.lock.json")
  })
})
