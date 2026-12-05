#!/usr/bin/env tsx
// Standalone Disp -> WebAssembly compiler CLI (`npm run build:wasm`):
//   Compiles any eligible first-order Disp definition(s) via Phase F0a (`auto-compile.ts`)
//   with optional Layer 1 pre-lowering passes (`--egraph`, `--unboxed-nat`, `--linear-mem`)
//   and live zero-trust CompCert/Layer-1 kernel certification (on by default; opt out with
//   `--no-certify`, `strictKernel: true`),
//   emitting real `.wasm` binary bytes via `wasmEmitBytes` and/or persisting into `RefinementStore`.
//
// Usage:
//   npm run build:wasm -- <file.disp> [--fn=<name>] [--out=<file.wasm>] [--raw]
//     [--egraph] [--unboxed-nat] [--linear-mem] [--no-certify] [--skip-universal]
//     [--force-recertify] [--store=<dir>]

import { writeFileSync } from "node:fs"
import { resolve } from "node:path"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import {
  DEFAULT_STORE_DIR,
  RefinementStore,
  computeKernelHash,
  hashTreeHandle,
  type CertKind,
} from "../src/opt/store.js"
import {
  autoCompileDispFiles,
  loadFoKernelCertHarness,
} from "../evaluators/wasm-eval/flywheel/auto-compile.js"
import { resolveListHandles, resolveNatHandles } from "../evaluators/wasm-eval/flywheel/fo-layer1.js"
import {
  ensureFoCompilerAllCertified,
  ensureLayer1EgraphLawsCertified,
  ensureLayer1U64Certified,
  verifyLayer1AutoCompiledDef,
} from "../evaluators/wasm-eval/flywheel/kernel-accel.js"
import { calibrateHardwareCostModel, predictModuleLatencyNs } from "../evaluators/wasm-eval/flywheel/cost-model.js"

const args = process.argv.slice(2)
const hasFlag = (f: string) => args.includes(f)
const valOf = (name: string) => {
  const pref = `--${name}=`
  return args.find(a => a.startsWith(pref))?.slice(pref.length)
}

if (hasFlag("--help") || hasFlag("-h") || args.length === 0) {
  console.log(
    "usage: npm run build:wasm -- <file.disp> [--fn=<name>] [--out=<file.wasm>] [--raw] " +
    "[--egraph] [--unboxed-nat] [--linear-mem] [--no-certify] [--skip-universal] [--force-recertify] [--store=<dir>]",
  )
  console.log("  --egraph           enable Layer 1 proof-producing Disp e-graph (DiffList / deforestation / algebraic laws)")
  console.log("  --unboxed-nat      enable Layer 1 automatic guarded unboxed U64 lowering on Nat regions")
  console.log("  --linear-mem       enable F2 O(1) linear-memory assoc-list lowering")
  console.log("  --certify          certify compiled definitions under strictKernel: true (default)")
  console.log("  --no-certify       skip live kernel certification (faster iteration; emits uncertified views)")
  console.log("  --skip-universal   skip re-running universal theorems (structural per-def check only)")
  console.log("  --force-recertify  ignore cached universal theorem receipts")
  process.exit(0)
}

if (!wasmEvalAvailable()) {
  console.error("build:wasm requires evaluators/wasm-eval/artifacts/wasm_eval.node (run evaluators/wasm-eval/build-native.sh)")
  process.exit(1)
}

const file = args.find(a => !a.startsWith("-"))
if (!file) {
  console.error("build:wasm: missing <file.disp>")
  process.exit(1)
}

const fnName = valOf("fn")
const outPath = valOf("out")
const storeDir = valOf("store")
const raw = hasFlag("--raw")
const egraphOpt = hasFlag("--egraph")
const unboxedNat = hasFlag("--unboxed-nat")
const linearMemMaps = hasFlag("--linear-mem")
const certify = !hasFlag("--no-certify")
const skipUniversal = hasFlag("--skip-universal")
const forceRecertify = hasFlag("--force-recertify")

const session = wasmEvalBackend.createSession()
const t0 = performance.now()
const filterNames = fnName ? new Set([fnName]) : undefined
const { compiled, skipped, coreByHandle } = autoCompileDispFiles(session, [file], {
  raw,
  filterNames,
  egraphOpt,
  unboxedNat,
  linearMemMaps,
})
const compileMs = performance.now() - t0

if (compiled.length === 0) {
  console.error(`[build:wasm] no eligible functions compiled from ${file} (skipped: ${skipped.join(", ")})`)
  process.exit(1)
}

const receiptDir = storeDir ?? DEFAULT_STORE_DIR
const store = storeDir ? new RefinementStore(storeDir) : null
const costModel = store ? calibrateHardwareCostModel(session, { reps: 100 }) : undefined
const hashMemo = new Map<number, string>()
const kernelHash = computeKernelHash()

let certSess: ReturnType<typeof wasmEvalBackend.createSession> | null = null
let harness: ReturnType<typeof loadFoKernelCertHarness> | null = null
let certifiedEgraphLemmas: ReadonlySet<string> = new Set()
let certifiedU64Ops: ReadonlySet<string> = new Set()
let listHandles: ReturnType<typeof resolveListHandles> | undefined
let natHandles: ReturnType<typeof resolveNatHandles> | undefined
const xferMemo = new Map<number, number>()
const verifiedHandleCache = new Set<number>()

if (certify) {
  certSess = wasmEvalBackend.createSession({ strictKernel: true })
  harness = loadFoKernelCertHarness(certSess)
  const comp = ensureFoCompilerAllCertified(receiptDir, certSess, harness, {
    verifyCompilerTheorem: !skipUniversal,
    forceRecertify,
  })
  if (!comp.ok) {
    console.error("[build:wasm] universal Fo.certify_all verification failed")
    process.exit(1)
  }
  const anyEgraph = compiled.some(d => d.egraphReport?.improved)
  const anyU64 = compiled.some(d => d.unboxedNatReport?.applied)
  if (anyEgraph) {
    const eg = ensureLayer1EgraphLawsCertified(receiptDir, {
      forceRecertify,
      checkModules: !skipUniversal,
    })
    if (!eg.ok) {
      console.error("[build:wasm] Layer 1 e-graph laws verification failed")
      process.exit(1)
    }
    certifiedEgraphLemmas = eg.lemmas
    listHandles = resolveListHandles(session)
  }
  if (anyU64) {
    const allOps = [...new Set(compiled.flatMap(d => d.unboxedNatReport?.opsLowered ?? []))]
    const u64 = ensureLayer1U64Certified(receiptDir, allOps, {
      forceRecertify,
      verifyOps: !skipUniversal,
    })
    if (!u64.ok) {
      console.error(`[build:wasm] Layer 1 U64 theorem verification failed for ops: ${allOps.join(",")}`)
      process.exit(1)
    }
    certifiedU64Ops = u64.certifiedOps
  }
  if (anyEgraph || anyU64) {
    natHandles = resolveNatHandles(session)
  }
}

const passesNote = [
  egraphOpt ? "egraph" : null,
  unboxedNat ? "unboxed-nat" : null,
  linearMemMaps ? "linear-mem" : null,
  certify ? "certify" : null,
].filter(Boolean).join(",") || "base"

console.log(`[build:wasm] compiled ${compiled.length} function(s) from ${file} in ${compileMs.toFixed(0)}ms (passes=${passesNote}, skipped=${skipped.length})`)
let certFailures = 0

for (const def of compiled) {
  const bytes = session.wasmEmitBytes(def.progHandle)
  const byteNote = bytes ? `${bytes.length} bytes` : "tree-host-abi"
  const tags: string[] = []
  if (def.egraphReport?.improved) tags.push(`egraph:${def.egraphReport.lemmasUsed.join(",")}`)
  if (def.unboxedNatReport?.applied) tags.push(`u64:${def.unboxedNatReport.opsLowered.join(",")}`)
  if (def.linearMemApplied) tags.push(`mem:${def.foModule.memWords ?? 256}w`)

  let proofKind: CertKind = "bounded-exhaustive"
  let certName = tags.length > 0 ? `F0a.build_wasm(${tags.join("+")})` : "F0a.build_wasm"
  let certTag = ""

  if (certify && certSess && harness) {
    const cv = verifyLayer1AutoCompiledDef(session, certSess, harness, def, coreByHandle, {
      certifiedEgraphLemmas,
      certifiedU64Ops,
      listHandles,
      natHandles,
      xferMemo,
      verifiedHandleCache,
    })
    if (cv.ok) {
      proofKind = "kernel-certified"
      certName = cv.certName
      certTag = ` [kernel-certified ${cv.ms.toFixed(0)}ms]`
    } else {
      certFailures++
      certTag = ` [CERT-FAILED:${cv.stage}]`
    }
  }

  const passTag = tags.length > 0 ? ` (${tags.join("; ")})` : ""
  console.log(`  - ${def.name.padEnd(22)} arity=${def.arity} fns=${def.foModule.fns.length} ops=${String(def.ops).padStart(4)} wasm=${byteNote}${passTag}${certTag}`)

  if (outPath && (!fnName || def.name === fnName) && bytes) {
    writeFileSync(resolve(outPath), bytes)
    console.log(`[build:wasm] wrote ${bytes.length} bytes to ${outPath}`)
  }
  if (store && (!certify || proofKind === "kernel-certified")) {
    const specHash = hashTreeHandle(session, def.handle, hashMemo)
    store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: {
        kind: proofKind,
        certName,
        verifiedByKernelHash: proofKind === "kernel-certified" ? kernelHash : undefined,
      },
      metrics: {
        wasmOps: def.ops,
        instrCount: def.ops,
        wasmBytes: bytes?.length,
        calibratedNs: predictModuleLatencyNs(def.wasmModule, costModel),
        jitNs: predictModuleLatencyNs(def.wasmModule, costModel),
      },
      wasmBytesB64: bytes ? Buffer.from(bytes).toString("base64") : undefined,
    })
  }
}

certSess?.dispose()
session.dispose()
if (certFailures > 0) {
  console.error(`[build:wasm] ${certFailures} function(s) failed certification (pass --no-certify to skip)`)
  process.exit(1)
}
