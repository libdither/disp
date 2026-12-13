#!/usr/bin/env tsx
/// Build, CompCert-certify, or verify the hash-linked fast x86-64 kernel + `auto.disp` bundle.
///
/// Modes:
///   npm run opt:fast-cache -- --write-lock   Build + certify all views, write payload & `core/fast-cache.lock.json`.
///   npm run opt:fast-cache -- --check-lock   Build + certify all views, write payload, assert exact match with `core/fast-cache.lock.json`.
///   npm run opt:fast-cache -- --verify-only  Fast (<50ms) fail-closed integrity + smoke check on existing lockfile & payload.

import { readFileSync } from "node:fs"
import { join, resolve } from "node:path"
import { collectSessionRoots, parseProgram } from "../src/compile.js"
import { trustedKernelLocks } from "../src/elab/verify-cache.js"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../src/eval/wasm-eval.js"
import { repoRoot } from "../src/eval/worktree.js"
import {
  FAST_BUNDLE_TARGETS,
  FAST_CACHE_LOCK_REL,
  computeBundleSha256,
  computeFastCacheInputs,
  computeSoundnessProofs,
  computeSpecsDagSha256,
  computeTconstsSha256,
  computeViewDigest,
  fastBundlePayloadPath,
  packHandlesListToDag,
  packTconstsToDag,
  pinnedHashInKernelLocks,
  primaryFastBundleDir,
  sha256Bytes,
  unpackTconstsFromDag,
  verifyFastBundle,
  verifyFastBundleRuntimeSmoke,
  writeJsonAtomic,
  type FastBundlePayload,
  type FastBundlePayloadView,
  type FastBundleSmokeCheck,
  type FastBundleViewEntry,
  type FastCacheLockfile,
} from "../src/opt/fast-bundle.js"
import { canonicalJson, hashTreeHandle } from "../src/opt/store.js"
import {
  createX86Compiler,
  loadX86CertHarness,
  verifyX86Emission,
} from "../src/x86/backend.js"
import { treeBuilder } from "../evaluators/wasm-eval/flywheel/ast.js"
import {
  autoCompileDispFiles,
  loadFoKernelCertHarness,
  verifyBaseFoProvenance,
} from "../evaluators/wasm-eval/flywheel/auto-compile.js"

function sha256Canonical(v: unknown): string {
  return sha256Bytes(Buffer.from(canonicalJson(v), "utf-8"))
}

function buildSmokeCheck(root: string, rowHasSpecHash: string): FastBundleSmokeCheck {
  const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  try {
    const decls = parseProgram(
      [
        `open use "${join(root, "core/kernel.disp")}"`,
        `_row_base := ROW_BASE`,
        `_row_pure := ROW_PURE`,
        `_tag_pi := Cap.Pi`,
        `_tag_w := Cap.W`,
        `_res_hit := row_has(ROW_BASE, Cap.Pi)`,
        `_res_miss := row_has(ROW_PURE, Cap.Pi)`,
        `_res_miss_w := row_has(ROW_BASE, Cap.W)`,
      ].join("\n") + "\n",
      join(root, "_fast_bundle_smoke.disp"),
      { session: s as unknown as Session<Tree> },
    )
    const by = new Map<string, number>()
    for (const d of decls) {
      if (d.name && d.tree !== undefined) by.set(d.name, d.tree as unknown as number)
    }
    const rowBase = s.dumpTernary(by.get("_row_base")!)
    const rowPure = s.dumpTernary(by.get("_row_pure")!)
    const tagPi = s.dumpTernary(by.get("_tag_pi")!)
    const tagW = s.dumpTernary(by.get("_tag_w")!)
    return {
      viewName: "row_has",
      specHash: rowHasSpecHash,
      cases: [
        { argTernaries: [rowBase, tagPi], expectedTernary: s.dumpTernary(by.get("_res_hit")!) },
        { argTernaries: [rowPure, tagPi], expectedTernary: s.dumpTernary(by.get("_res_miss")!) },
        { argTernaries: [rowBase, tagW], expectedTernary: s.dumpTernary(by.get("_res_miss_w")!) },
      ],
    }
  } finally {
    s.dispose()
  }
}

function buildAndCertify(root: string): { lock: FastCacheLockfile; payload: FastBundlePayload } {
  const tAll0 = performance.now()
  const inputs = computeFastCacheInputs(root)
  const soundnessProofs = computeSoundnessProofs(root, inputs.kernelRootSha256)
  const kernelLocks = trustedKernelLocks(root)
  if (!kernelLocks) throw new Error(`Missing core/kernel.lock.json under ${root}`)

  const compileS = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  const certS = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  const compiler = createX86Compiler({ bootstrap: true, repoRoot: root })
  try {
    // Reclaim parser and certification scratch while preserving every cached
    // tree handle, including interned strings and words in the shared builders.
    const harnessRoots = (harness: object) => [
      ...treeBuilder(certS).roots(),
      ...collectSessionRoots(certS as unknown as Session<Tree>) as unknown as number[],
      ...Object.values(harness).filter((v): v is number => typeof v === "number"),
    ]
    certS.beginScope()
    const foHarness = loadFoKernelCertHarness(certS)
    certS.endScope(harnessRoots(foHarness))
    certS.beginScope()
    const x86Harness = loadX86CertHarness(certS, root)
    certS.endScope([
      ...harnessRoots(x86Harness),
      ...x86Harness.jitViews.flatMap(v => [v.fnHandle, ...v.tconsts]),
    ])

    const hashMemo = new Map<number, string>()
    const xferMemo = new Map<number, number>()
    const seenSpecHash = new Set<string>()
    const specHandles: number[] = []
    const viewEntries: FastBundleViewEntry[] = []
    const payloadViews: FastBundlePayloadView[] = []

    for (const group of FAST_BUNDLE_TARGETS) {
      const wanted = new Set(group.names)
      const auto = autoCompileDispFiles(compileS, [resolve(root, group.file)], {
        raw: group.raw,
        filterNames: wanted,
      })
      if (auto.skipped.length > 0) {
        throw new Error(`[fast-cache] autoCompile skipped defs in ${group.file}: ${auto.skipped.join(", ")}`)
      }
      const byName = new Map(auto.compiled.map(d => [d.name, d]))
      for (const name of group.names) {
        const def = byName.get(name)
        if (!def) {
          throw new Error(`[fast-cache] expected def '${name}' not compiled from ${group.file}`)
        }
        const specHash = hashTreeHandle(compileS, def.handle, hashMemo)
        if (seenSpecHash.has(specHash)) continue
        seenSpecHash.add(specHash)

        const pinned = pinnedHashInKernelLocks(kernelLocks, name)
        const inKernelLock = pinned !== null
        if (inKernelLock && pinned !== specHash) {
          throw new Error(
            `[fast-cache] '${name}' specHash (${specHash}) != core/kernel.lock.json (${pinned})`,
          )
        }

        // Canonical verified-by-construction `x86_emit_fo_mod` lowering (`lib/x86/proofs.disp:x86_structural_v1`)
        // The first emission installs the compiler's session-wide constants.
        // Later views only share the transferred specification DAG.
        if (viewEntries.length) {
          compileS.beginScope()
          certS.beginScope()
        }
        const art = compiler.compileFoModule(compileS, def.foModule, { optimize: false })
        const base = verifyBaseFoProvenance(
          compileS,
          certS,
          foHarness,
          def,
          def.foModule,
          auto.coreByHandle,
          xferMemo,
        )
        if (!base.ok || base.baseFoModH === undefined) {
          throw new Error(`[fast-cache] base FO provenance verification failed for '${name}': ${base.stage}`)
        }
        const tconstsDag = packTconstsToDag(compileS, art.tconsts)
        const certTconsts = unpackTconstsFromDag(certS, tconstsDag, art.tconsts.length)
        const cert = verifyX86Emission(certS, x86Harness, compiler, {
          optFoModH: base.baseFoModH,
          bytes: art.bytes,
          tconsts: certTconsts,
          optimized: false,
        })
        if (!cert.ok || !cert.tvVerified) {
          throw new Error(`[fast-cache] x86 structural certification failed for '${name}': ${cert.stage}`)
        }

        if (viewEntries.length) {
          certS.endScope([...treeBuilder(certS).roots(), ...xferMemo.values()])
          compileS.endScope([...treeBuilder(compileS).roots(), ...xferMemo.keys()])
        }
        const rawFoModSha256 = sha256Canonical(def.provenance!.rawFoModule)
        const optFoModSha256 = sha256Canonical(def.foModule)
        const x86BytesSha256 = sha256Bytes(art.bytes)
        const tconstsSha256 = computeTconstsSha256(tconstsDag)
        const certKind = cert.certKind ?? "kernel-certified"
        const certChain = [
          kernelLocks.rootSha256,
          specHash,
          rawFoModSha256,
          optFoModSha256,
          x86BytesSha256,
          tconstsSha256,
        ]
        const entryBody: Omit<FastBundleViewEntry, "viewDigest"> = {
          name,
          sourceFile: group.file,
          specHash,
          inKernelLock,
          arity: def.arity,
          memWords: def.foModule.memWords ?? 0,
          rawFoModSha256,
          optFoModSha256,
          x86BytesSha256,
          x86BytesLen: art.bytes.length,
          tconstsSha256,
          tconstsCount: art.tconsts.length,
          certKind,
          certStage: cert.stage,
          tvVerified: Boolean(cert.tvVerified),
          certChain,
        }
        const viewDigest = computeViewDigest(entryBody)
        specHandles.push(def.handle)
        viewEntries.push({ ...entryBody, viewDigest })
        payloadViews.push({
          name,
          specHash,
          arity: def.arity,
          memWords: def.foModule.memWords ?? 0,
          certKind,
          bytesB64: Buffer.from(art.bytes).toString("base64"),
          tconstsDag,
          viewDigest,
        })
        console.log(
          `[fast-cache] certified ${name.padEnd(22)} ${String(art.bytes.length).padStart(6)}B  compile=${(art.compileMs / 1000).toFixed(2)}s  base=${(base.ms / 1000).toFixed(2)}s  cert=${(cert.ms / 1000).toFixed(2)}s  lock=${inKernelLock}`,
        )
      }
    }

    const rowHasEntry = viewEntries.find(v => v.name === "row_has")
    if (!rowHasEntry) throw new Error("[fast-cache] required smoke-check view 'row_has' missing")
    const smokeCheck = buildSmokeCheck(root, rowHasEntry.specHash)
    const specsDag = packHandlesListToDag(compileS, specHandles)
    const specsDagSha256 = computeSpecsDagSha256(specsDag)

    const lockBody: Omit<FastCacheLockfile, "bundleSha256"> = {
      schemaVersion: 1,
      inputs,
      soundnessProofs,
      smokeCheck,
      specsDagSha256,
      views: viewEntries,
    }
    const bundleSha256 = computeBundleSha256(lockBody)
    const lock: FastCacheLockfile = { ...lockBody, bundleSha256 }
    const payload: FastBundlePayload = {
      schemaVersion: 1,
      bundleSha256,
      inputs,
      specsDag,
      views: payloadViews,
    }
    console.log(
      `[fast-cache] built & certified ${viewEntries.length} views in ${((performance.now() - tAll0) / 1000).toFixed(2)}s -> bundleSha256=${bundleSha256}`,
    )
    return { lock, payload }
  } finally {
    compiler.dispose()
    certS.dispose()
    compileS.dispose()
  }
}

function runVerifyOnly(root: string, lockPath: string, bundleDir: string): void {
  const res = verifyFastBundle({ root, lockPath, bundleDir })
  if (!res.ok) {
    console.error(`[fast-cache] VERIFY FAILED (${res.code}${res.tamper ? ", TAMPER" : ""}): ${res.reason}`)
    process.exit(1)
  }
  const s = wasmEvalBackend.createSession() as unknown as WasmEvalSession
  try {
    const smoke = verifyFastBundleRuntimeSmoke(s, res)
    if (!smoke.ok) {
      console.error(`[fast-cache] SMOKE FAILED: ${smoke.reason}`)
      process.exit(1)
    }
    console.log(
      `[fast-cache] verified OK: bundle=${res.lock.bundleSha256.slice(0, 16)} views=${res.lock.views.length} verify=${res.ms.toFixed(1)}ms smoke=${smoke.ms.toFixed(1)}ms payload=${res.payloadPath}`,
    )
  } finally {
    s.dispose()
  }
}

function main(): void {
  const args = new Set(process.argv.slice(2))
  const writeLock = args.has("--write-lock")
  const checkLock = args.has("--check-lock")
  const verifyOnly = args.has("--verify-only")
  const modeCount = Number(writeLock) + Number(checkLock) + Number(verifyOnly)
  if (modeCount !== 1) {
    console.error("Usage: tsx scripts/build-fast-cache.ts (--write-lock | --check-lock | --verify-only)")
    process.exit(2)
  }

  const root = repoRoot()
  const lockPath = join(root, FAST_CACHE_LOCK_REL)
  const bundleDir = primaryFastBundleDir(root)

  if (verifyOnly) {
    runVerifyOnly(root, lockPath, bundleDir)
    return
  }

  const { lock, payload } = buildAndCertify(root)
  const payloadPath = fastBundlePayloadPath(lock.bundleSha256, bundleDir)
  writeJsonAtomic(payloadPath, payload, false)
  console.log(`[fast-cache] wrote payload -> ${payloadPath}`)

  if (writeLock) {
    writeJsonAtomic(lockPath, lock, true)
    console.log(`[fast-cache] wrote lockfile -> ${lockPath}`)
  } else if (checkLock) {
    let existingRaw: string
    try {
      existingRaw = readFileSync(lockPath, "utf-8")
    } catch {
      console.error(`[fast-cache] missing ${FAST_CACHE_LOCK_REL}; run \`npm run opt:fast-cache -- --write-lock\``)
      process.exit(1)
    }
    const expectedRaw = JSON.stringify(lock, null, 2) + "\n"
    if (existingRaw !== expectedRaw) {
      const existing = JSON.parse(existingRaw) as Partial<FastCacheLockfile>
      console.error(
        `[fast-cache] LOCKFILE MISMATCH: committed bundleSha256=${existing.bundleSha256 ?? "<none>"} != rebuilt ${lock.bundleSha256}`,
      )
      if (existing.inputs) {
        for (const k of Object.keys(lock.inputs) as Array<keyof typeof lock.inputs>) {
          if (existing.inputs[k] !== lock.inputs[k]) {
            console.error(`  inputs.${k}: committed=${existing.inputs[k]} != rebuilt=${lock.inputs[k]}`)
          }
        }
      }
      if (existing.specsDagSha256 !== lock.specsDagSha256) {
        console.error(`  specsDagSha256: committed=${existing.specsDagSha256} != rebuilt=${lock.specsDagSha256}`)
      }
      console.error("Run `npm run opt:fast-cache -- --write-lock` and commit `core/fast-cache.lock.json`.")
      process.exit(1)
    }
    console.log(`[fast-cache] lockfile matches ${FAST_CACHE_LOCK_REL} bit-for-bit!`)
  }

  // Self-verify the written payload + lockfile (including RWX smoke parity!)
  runVerifyOnly(root, lockPath, bundleDir)
}

main()
