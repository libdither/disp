/// Stage-timing profiler for Disp's native x86-64 compiler, native frontend, structural certifier,
/// and pure-Wasm runtime bundle (`npx tsx scripts/perf-profile.ts [--cold]`).

import { existsSync, readdirSync, statSync } from "node:fs"
import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import type { Tree } from "../src/eval/eager.js"
import type { Session } from "../src/eval/types.js"
import { wasmEvalAvailable, wasmEvalBackend } from "../src/eval/wasm-eval.js"
import { clearNativeFrontendCache, loadNativeFrontend } from "../src/frontend/native_driver.js"
import {
  clearX86BootstrapCache,
  compileDispFileNativeX86,
  createX86Compiler,
  loadX86CertHarness,
  x86CacheDir,
  x86DiskCacheEnabled,
} from "../src/x86/backend.js"
import { clearPureWasmCache, hydratePureWasmRuntime } from "../evaluators/wasm-eval/flywheel/pure-wasm.js"

const ROOT = resolve(dirname(fileURLToPath(import.meta.url)), "..")

interface StageRow {
  stage: string
  ms: number
  detail: string
}

function fmtMs(ms: number): string {
  return ms >= 100 ? `${ms.toFixed(0)} ms` : `${ms.toFixed(1)} ms`
}

function printTable(rows: readonly StageRow[], totalMs: number, modeLabel: string): void {
  const stageWidth = Math.max("Stage".length, ...rows.map(r => r.stage.length))
  const msWidth = Math.max("Wall Time".length, ...rows.map(r => fmtMs(r.ms).length), fmtMs(totalMs).length)
  const sep = `${"-".repeat(stageWidth + 2)}+${"-".repeat(msWidth + 2)}+${"-".repeat(48)}`

  console.log(`\nDisp x86/Frontend/Pure-Wasm Stage Profile (${modeLabel})`)
  console.log(sep)
  console.log(` ${"Stage".padEnd(stageWidth)} | ${"Wall Time".padStart(msWidth)} | Details`)
  console.log(sep)
  for (const r of rows) {
    console.log(` ${r.stage.padEnd(stageWidth)} | ${fmtMs(r.ms).padStart(msWidth)} | ${r.detail}`)
  }
  console.log(sep)
  console.log(` ${"TOTAL".padEnd(stageWidth)} | ${fmtMs(totalMs).padStart(msWidth)} |`)
  console.log(sep)
}

function printCacheInventory(): void {
  const dir = x86CacheDir(ROOT)
  if (!existsSync(dir)) {
    console.log(`\nDisk cache (${dir}): <not present>`)
    return
  }
  const files = readdirSync(dir)
    .filter(f => f.endsWith(".json"))
    .sort()
  if (files.length === 0) {
    console.log(`\nDisk cache (${dir}): <empty>`)
    return
  }
  let totalBytes = 0
  console.log(`\nDisk cache (${dir}):`)
  for (const f of files) {
    const sz = statSync(join(dir, f)).size
    totalBytes += sz
    console.log(`  - ${f} (${(sz / 1024).toFixed(1)} KB)`)
  }
  console.log(`  Total: ${(totalBytes / 1024).toFixed(1)} KB across ${files.length} file(s)`)
}

function main(): void {
  const cold = process.argv.includes("--cold")
  const diskEnabled = x86DiskCacheEnabled()

  if (!wasmEvalAvailable()) {
    console.error("perf-profile: wasm-eval native addon is not available")
    process.exit(1)
  }

  if (cold) {
    clearX86BootstrapCache()
    clearNativeFrontendCache()
    clearPureWasmCache()
  }

  const rows: StageRow[] = []
  const tAll0 = performance.now()

  const sUnaccel = wasmEvalBackend.createSession()
  const sWork = wasmEvalBackend.createSession()
  const sPure = wasmEvalBackend.createSession()
  let compiler: ReturnType<typeof createX86Compiler> | null = null

  try {
    // 1. createX86Compiler
    const tBoot0 = performance.now()
    compiler = createX86Compiler({ bootstrap: true, repoRoot: ROOT, forceCold: cold })
    const tBoot = performance.now() - tBoot0
    rows.push({
      stage: "createX86Compiler",
      ms: tBoot,
      detail: `mode=${compiler.bootstrapMode} stage1=${compiler.stage1Bytes?.length ?? 0}B fixpoint=${compiler.selfOptReport?.fixpoint ?? false}`,
    })

    // 2. loadNativeFrontend(unaccel)
    const tFe0 = performance.now()
    const feUnaccel = loadNativeFrontend(sUnaccel as unknown as Session<Tree>, {
      accelerateWasm: false,
      accelerateX86: false,
      forceCold: cold,
    })
    const tFeUnaccel = performance.now() - tFe0
    rows.push({
      stage: "loadNativeFrontend(unaccel)",
      ms: tFeUnaccel,
      detail: `exports=${feUnaccel.exports.size}`,
    })

    // 3. loadNativeFrontend(accelerateX86)
    const tFeX0 = performance.now()
    const feX86 = loadNativeFrontend(sWork as unknown as Session<Tree>, {
      accelerateX86: true,
      forceCold: cold,
    })
    const tFeX86 = performance.now() - tFeX0
    rows.push({
      stage: "loadNativeFrontend(accelerateX86)",
      ms: tFeX86,
      detail: `accelerated=${feX86.accelerated.length} [${feX86.accelerated.join(", ")}]`,
    })

    // 4. loadX86CertHarness
    const tCert0 = performance.now()
    const harness = loadX86CertHarness(sWork, ROOT, { forceCold: cold })
    const tCert = performance.now() - tCert0
    rows.push({
      stage: "loadX86CertHarness",
      ms: tCert,
      detail: "4 kernel-verified handles hydrated",
    })

    // 5. compileDispFileNativeX86(lib/nat.disp:Nat.mul, certify:true)
    const tMul0 = performance.now()
    const mulRes = compileDispFileNativeX86(sWork, join(ROOT, "lib/nat.disp"), ["Nat.mul"], {
      compiler,
      frontend: feX86,
      certHarness: harness,
      raw: true,
      optimize: true,
      certify: true,
    })
    const tMul = performance.now() - tMul0
    const mulDef = mulRes.compiled[0]
    if (!mulDef || !mulDef.certResult?.ok) {
      throw new Error(`Nat.mul compile/cert failed: ${JSON.stringify(mulRes.skipped)}`)
    }
    rows.push({
      stage: "compileDispFileNativeX86(lib/nat.disp:Nat.mul, certify:true)",
      ms: tMul,
      detail: `${mulDef.bytes.length}B extract=${fmtMs(mulDef.extractMs)} emit=${fmtMs(mulDef.compileMs)} cert=${fmtMs(mulDef.certResult.ms)}`,
    })

    // 6. compileDispFileNativeX86(lib/raw_util.disp:raw_rev, certify:true)
    const tRev0 = performance.now()
    const revRes = compileDispFileNativeX86(sWork, join(ROOT, "lib/raw_util.disp"), ["raw_rev"], {
      compiler,
      frontend: feX86,
      certHarness: harness,
      raw: true,
      optimize: true,
      certify: true,
    })
    const tRev = performance.now() - tRev0
    const revDef = revRes.compiled[0]
    if (!revDef || !revDef.certResult?.ok) {
      throw new Error(`raw_rev compile/cert failed: ${JSON.stringify(revRes.skipped)}`)
    }
    rows.push({
      stage: "compileDispFileNativeX86(lib/raw_util.disp:raw_rev, certify:true)",
      ms: tRev,
      detail: `${revDef.bytes.length}B extract=${fmtMs(revDef.extractMs)} emit=${fmtMs(revDef.compileMs)} cert=${fmtMs(revDef.certResult.ms)}`,
    })

    // 7. hydratePureWasmRuntime
    const tPure0 = performance.now()
    const pureRt = hydratePureWasmRuntime(sPure, ROOT, { forceCold: cold })
    const tPure = performance.now() - tPure0
    rows.push({
      stage: "hydratePureWasmRuntime",
      ms: tPure,
      detail: `wasmAccel=${pureRt.wasmAccelerated} feAccel=${pureRt.frontend.accelerated.length} exports=${pureRt.frontend.exports.size}`,
    })

    const totalMs = performance.now() - tAll0
    const modeLabel = `${cold ? "COLD" : "WARM"}, diskCache=${diskEnabled ? "ON" : "OFF (DISP_X86_CACHE=0)"}`
    printTable(rows, totalMs, modeLabel)
    printCacheInventory()
  } finally {
    compiler?.dispose()
    sUnaccel.dispose()
    sWork.dispose()
    sPure.dispose()
  }
}

main()
