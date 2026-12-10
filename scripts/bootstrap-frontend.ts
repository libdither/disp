#!/usr/bin/env tsx
// Phase E: Real Stage-0 -> Stage-1 -> Stage-2 Native Disp Frontend Bootstrap Verifier.
//
// Proves that `lib/frontend/frontend.disp` (Phases A–D) reaches a bit-for-bit hash-consed
// fixed point when compiling itself:
//   - Stage 0 (Seed):   TS host elaborates `lib/frontend/frontend.disp` -> Stage-0 exports
//   - Stage 1 (Native): Stage-0 native Disp frontend compiles `lib/frontend/frontend.disp`
//                       (plus `prelude.disp`, `list.disp`, `syntax/vm.disp`, `cir.disp`,
//                       `bracket.disp`, `readback.disp`, `expr.disp`, `parse.disp`,
//                       `state.disp`, `module.disp`) -> Stage-1 exports
//   - Stage 2 (Fixed):  Stage-1's OWN compiled exports compile `lib/frontend/frontend.disp`
//                       from scratch (fresh cache) -> Stage-2 exports
//
// Asserts `Stage-1 === Stage-2` AND `Stage-1 === Stage-0` for EVERY exported definition!
//
// Usage:
//   npx tsx scripts/bootstrap-frontend.ts [--evaluator=<name>] [--no-wasm] [--manifest=<path>]

import { createHash } from "node:crypto"
import { readFileSync, writeFileSync } from "node:fs"
import { resolve } from "node:path"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { getBackend, defaultBackendName } from "../src/eval/registry.js"
import {
  loadNativeFrontend,
  createNativeFrontendFromExports,
  runNativeFile,
  treeEq,
} from "../src/frontend/native_driver.js"

const FRONTEND_FILES = [
  "lib/prelude.disp",
  "lib/list.disp",
  "lib/raw_util.disp",
  "lib/parser.disp",
  "lib/syntax/vm.disp",
  "lib/frontend/cir.disp",
  "lib/frontend/bracket.disp",
  "lib/frontend/readback.disp",
  "lib/frontend/expr.disp",
  "lib/frontend/desugar_mutual.disp",
  "lib/frontend/desugar.disp",
  "lib/frontend/pretty.disp",
  "lib/frontend/parse.disp",
  "lib/frontend/state.disp",
  "lib/frontend/module.disp",
  "lib/frontend/frontend.disp",
]

function sha256(s: string): string {
  return createHash("sha256").update(s).digest("hex")
}

function digestExportMap(S: Session<Tree>, exportsMap: Map<string, Tree>): { overall: string; perExport: Record<string, string> } {
  const names = [...exportsMap.keys()].sort()
  const perExport: Record<string, string> = {}
  const h = createHash("sha256")
  for (const nm of names) {
    const d = sha256(S.dumpTernary(exportsMap.get(nm)!))
    perExport[nm] = d
    h.update(`${nm}:${d}\n`)
  }
  return { overall: h.digest("hex"), perExport }
}

export interface BootstrapManifest {
  evaluator: string
  accelerateWasm: boolean
  acceleratedFns: string[]
  sourceDigests: Record<string, string>
  exportCount: number
  stage0Digest: string
  stage1Digest: string
  stage2Digest: string
  matchesStage0: boolean
  fixedPointReached: boolean
  stage1Steps: number
  stage2Steps: number
  timingsMs: { stage0: number; stage1: number; stage2: number }
}

export function runBootstrap(opts: { evaluator?: string; accelerateWasm?: boolean } = {}): BootstrapManifest {
  const evaluator = opts.evaluator ?? defaultBackendName
  const accelerateWasm = opts.accelerateWasm ?? true
  const session = getBackend(evaluator).createSession() as unknown as Session<Tree>
  const barrel = resolve("lib/frontend/frontend.disp")

  try {
    const sourceDigests: Record<string, string> = {}
    for (const rel of FRONTEND_FILES) {
      sourceDigests[rel] = sha256(readFileSync(resolve(rel), "utf-8"))
    }

    // Stage 0: Seed via TS host
    const t0 = performance.now()
    const stage0 = loadNativeFrontend(session, { accelerateWasm, barrelPath: barrel })
    const stage0Ms = performance.now() - t0
    const d0 = digestExportMap(session, stage0.exports)

    // Stage 1: Stage-0 native frontend compiles `lib/frontend/frontend.disp` (+ all deps)
    const t1 = performance.now()
    const stage1Res = runNativeFile(stage0, barrel, { raw: true, bypassCache: true })
    const stage1Ms = performance.now() - t1
    const d1 = digestExportMap(session, stage1Res.exports)

    // Stage 2: Stage-1's OWN compiled frontend compiles `lib/frontend/frontend.disp` from scratch!
    const stage1Rt = createNativeFrontendFromExports(session, stage1Res.exports, stage0.accelerated)
    const t2 = performance.now()
    const stage2Res = runNativeFile(stage1Rt, barrel, { raw: true, bypassCache: true })
    const stage2Ms = performance.now() - t2
    const d2 = digestExportMap(session, stage2Res.exports)

    // Verify exact hash-cons identity on every export!
    const mismatches01: string[] = []
    const mismatches12: string[] = []
    for (const [nm, s0Tree] of stage0.exports) {
      const s1Tree = stage1Res.exports.get(nm)
      const s2Tree = stage2Res.exports.get(nm)
      if (s1Tree === undefined || !treeEq(session, s0Tree, s1Tree)) mismatches01.push(nm)
      if (s1Tree === undefined || s2Tree === undefined || !treeEq(session, s1Tree, s2Tree)) mismatches12.push(nm)
    }

    if (mismatches01.length > 0) {
      throw new Error(`Stage-0 vs Stage-1 mismatch on exports: ${mismatches01.join(", ")}`)
    }
    if (mismatches12.length > 0) {
      throw new Error(`Stage-1 vs Stage-2 fixed-point mismatch on exports: ${mismatches12.join(", ")}`)
    }

    return {
      evaluator,
      accelerateWasm,
      acceleratedFns: stage0.accelerated,
      sourceDigests,
      exportCount: stage0.exports.size,
      stage0Digest: d0.overall,
      stage1Digest: d1.overall,
      stage2Digest: d2.overall,
      matchesStage0: d0.overall === d1.overall,
      fixedPointReached: d1.overall === d2.overall,
      stage1Steps: stage1Res.steps,
      stage2Steps: stage2Res.steps,
      timingsMs: {
        stage0: Math.round(stage0Ms),
        stage1: Math.round(stage1Ms),
        stage2: Math.round(stage2Ms),
      },
    }
  } finally {
    ;(session as unknown as { dispose?: () => void }).dispose?.()
  }
}

if (process.argv[1] && process.argv[1].endsWith("bootstrap-frontend.ts")) {
  const args = process.argv.slice(2)
  const valOf = (name: string) => args.find(a => a.startsWith(`--${name}=`))?.slice(name.length + 3)
  const evaluator = valOf("evaluator")
  const manifestPath = valOf("manifest")
  const accelerateWasm = !args.includes("--no-wasm")

  const m = runBootstrap({ evaluator, accelerateWasm })
  console.log(`[bootstrap] evaluator=${m.evaluator} exports=${m.exportCount} wasm=[${m.acceleratedFns.join(",")}]`)
  console.log(`[bootstrap] Stage-0 digest: ${m.stage0Digest.slice(0, 16)}... (${m.timingsMs.stage0}ms)`)
  console.log(`[bootstrap] Stage-1 digest: ${m.stage1Digest.slice(0, 16)}... (${m.timingsMs.stage1}ms, ${m.stage1Steps} steps)`)
  console.log(`[bootstrap] Stage-2 digest: ${m.stage2Digest.slice(0, 16)}... (${m.timingsMs.stage2}ms, ${m.stage2Steps} steps)`)
  console.log(`[bootstrap] Stage-0 === Stage-1: ${m.matchesStage0} | Stage-1 === Stage-2 (FIXED POINT): ${m.fixedPointReached}`)
  if (manifestPath) {
    writeFileSync(resolve(manifestPath), JSON.stringify(m, null, 2) + "\n")
    console.log(`[bootstrap] wrote manifest to ${manifestPath}`)
  }
  if (!m.matchesStage0 || !m.fixedPointReached) process.exit(1)
}
