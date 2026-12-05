#!/usr/bin/env tsx
// One-shot optimization cache builder (`npm run opt:build`):
//   1. Auto-compiles high-leverage `T_1` kernel helpers (`advance_ev` outer stepper + break-even
//      `val.disp` / `eval.disp` lookups) via Phase F0a with DAG-safe `TConst`.
//   2. Live-certifies `ext_get`, `ext_put`, `raw_occurs` under `strictKernel: true` via Phase F0b
//      (`lib/wasm/fo_compiler.disp`), caching the universal `Fo.certify_compiler` receipt by digest.
//   3. Auto-compiles `seed/seed.disp` (`T_0` seed kernel: `seed_engine` + hot `env_*`/`resolve_head`/
//      `v_deliver`/`check_eq_go` helpers) so `seed` soundness proof runs accelerate automatically
//      under `--opt-objective=x86-latency` without hand-written JIT morphisms.
//
// Usage:
//   npm run opt:build [-- --fast | --strict-only | --no-seed | --force | --store=<dir>]

import { wasmEvalAvailable } from "../src/eval/wasm-eval.js"
import { DEFAULT_STORE_DIR, RefinementStore } from "../src/opt/store.js"
import {
  populateKernelAutoViews,
  populateLayer1StdlibViews,
  populateSeedAutoViews,
  populateSelfHostLinearMemViews,
} from "../evaluators/wasm-eval/flywheel/kernel-accel.js"

const args = process.argv.slice(2)
const hasFlag = (f: string) => args.includes(f)
const valOf = (name: string) => {
  const pref = `--${name}=`
  return args.find(a => a.startsWith(pref))?.slice(pref.length)
}

if (hasFlag("--help") || hasFlag("-h")) {
  console.log("usage: npm run opt:build [-- --fast | --strict-only | --no-seed | --force | --store=<dir>]")
  console.log("  --fast         skip F0b live kernel certification (auto-compile only, ~2s)")
  console.log("  --strict-only  store only F0b kernel-certified views")
  console.log("  --no-seed      skip seed/seed.disp (T_0) views")
  console.log("  --force        re-run Fo.certify_compiler even if cached receipt matches")
  console.log("  --store=<dir>  target RefinementStore directory (default: .disp-cache/refinements)")
  process.exit(0)
}

if (!wasmEvalAvailable()) {
  console.error("opt:build requires evaluators/wasm-eval/artifacts/wasm_eval.node (run evaluators/wasm-eval/build-native.sh)")
  process.exit(1)
}

const storeDir = valOf("store") ?? DEFAULT_STORE_DIR
const fast = hasFlag("--fast")
const strictOnly = hasFlag("--strict-only")
const includeSeed = !hasFlag("--no-seed")
const force = hasFlag("--force")

const store = new RefinementStore(storeDir)
console.log(`[opt:build] store=${storeDir} fast=${fast} strictOnly=${strictOnly} seed=${includeSeed}`)

const t0 = performance.now()
const kernelReport = populateKernelAutoViews(store, {
  certifyCoreInKernel: !fast,
  verifyCompilerTheorem: !fast,
  forceRecertify: force,
  includeBroadAuto: !strictOnly,
  includeOuterLoop: true,
  breakEvenOnly: true,
})
console.log(
  `[opt:build] T_1 kernel: ${kernelReport.autoCompiledCount} view(s) ` +
  `(${kernelReport.kernelCertifiedCount} kernel-certified, compilerCert=${kernelReport.compilerCertified}` +
  `${kernelReport.compilerCertMs > 0 ? ` ${(kernelReport.compilerCertMs / 1000).toFixed(1)}s` : " cached"})`,
)
for (const e of kernelReport.entries) {
  console.log(`  - ${e.name.padEnd(18)} arity=${e.arity} ops=${String(e.ops).padStart(4)} [${e.proofKind}]${e.certMs > 0 ? ` (${(e.certMs / 1000).toFixed(1)}s)` : ""}`)
}

if (includeSeed) {
  const seedReport = populateSeedAutoViews(store, {
    certifyInKernel: !fast,
    verifyCompilerTheorem: !fast,
  })
  console.log(
    `[opt:build] T_0 seed:   ${seedReport.entries.length} view(s) ` +
    `(${seedReport.kernelCertifiedCount} kernel-certified) in ${(seedReport.compileMs / 1000).toFixed(1)}s`,
  )
  for (const e of seedReport.entries) {
    console.log(`  - seed.${e.name.padEnd(17)} arity=${e.arity} ops=${String(e.ops).padStart(4)} [${e.proofKind}]${e.certMs > 0 ? ` (${(e.certMs / 1000).toFixed(1)}s)` : ""}`)
  }
}

const layer1Entries = populateLayer1StdlibViews(store, {
  certifyInKernel: !fast,
  verifyCompilerTheorem: !fast,
  verifyU64Theorems: !fast,
  verifyEgraphLaws: !fast,
  forceRecertify: force,
  strictOnly,
})
const layer1CertCount = layer1Entries.filter(e => e.proofKind === "kernel-certified").length
console.log(
  `[opt:build] Layer 1 stdlib: ${layer1Entries.length} view(s) ` +
  `(${layer1CertCount} kernel-certified, unboxed U64 + DiffList e-graph)`,
)
for (const e of layer1Entries) {
  console.log(
    `  - ${e.specName.padEnd(18)} arity=${e.arity} ops=${String(e.ops).padStart(4)} ` +
    `[${e.proofKind}] [${e.pass}: ${e.summary}]` +
    `${e.certMs > 0 ? ` (${(e.certMs / 1000).toFixed(1)}s)` : ""}`,
  )
}

if (!strictOnly) {
  const memEntries = populateSelfHostLinearMemViews(store)
  console.log(`[opt:build] F2 linear-mem: ${memEntries.length} view(s) (O(1) Wasm-1 linear-memory maps)`)
  for (const e of memEntries) {
    console.log(`  - ${e.specName.padEnd(18)} arity=${e.arity} ops=${String(e.ops).padStart(4)} mem=${e.memWords}w [LinearMemMap.equiv]`)
  }
}

const st = store.stats()
console.log(`[opt:build] done in ${((performance.now() - t0) / 1000).toFixed(1)}s — store has ${st.specs} specs, ${st.objects} views`)
console.log(`[opt:build] use with: npx tsx src/run.ts --evaluator=wasm-eval --opt-objective=x86-latency <file.disp>`)
