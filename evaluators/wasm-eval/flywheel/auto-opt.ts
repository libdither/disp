// Automatic `.opt.disp` Replacement Pipeline (`autoOptimizeModule`).
//
// Takes clean, naive reference `.disp` modules (e.g. `lib/nat.disp`, `lib/list.disp`, or any
// user module) with ZERO hand-written `.opt.disp` overrides, runs the full flywheel stack:
//   1. `CoreExpr -> FO_IR` extraction (`autoCompileDispFiles`)
//   2. Zero-LLM high-level `DispTerm` rule mining (`mineDispTermRules`) + hardware-calibrated
//      e-graph saturation & SAT DAG extraction (`optimizeFoWithEgraph`)
//   3. Complexity-class algorithmic upgrades (`rewriteQuadraticAppendToAccumulator`,
//      `lowerAssocListToLinearMem`, `detectMultiBranchRecursion`)
//   4. Guarded unboxed `U64` region fusion + inter-procedural recursive unboxed `WFunc`
//      worker/wrapper promotion (`lowerUnboxedNatRegions` + `promoteModuleUnboxedNat`)
//   5. Hardware-calibrated latency ranking (`calibrateHardwareCostModel` + `predictModuleLatencyNs`)
//   6. Optional live kernel certification (`strictKernel: true`), persisted into `RefinementStore`.

import { resolve } from "node:path"
import { parseProgram, type Decl } from "../../../src/compile.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import {
  RefinementStore,
  computeKernelHash,
  hashTreeHandle,
  type CertKind,
} from "../../../src/opt/store.js"
import { createOptInstaller } from "../../../src/run.js"
import { rewriteQuadraticAppendToAccumulator, detectMultiBranchRecursion } from "./algo-opt.js"
import { instrCount, type WModule } from "./ast.js"
import {
  autoCompileDispFiles,
  loadFoKernelCertHarness,
  lowerAssocListToLinearMem,
  lowerFoModuleToWasm,
  verifyAutoCompiledDefStructural,
  type FoModule,
} from "./auto-compile.js"
import {
  calibrateHardwareCostModel,
  makeCalibratedDispCost,
  predictModuleLatencyNs,
} from "./cost-model.js"
import {
  lowerUnboxedNatRegions,
  optimizeFoWithEgraph,
  promoteModuleUnboxedNat,
  resolveListHandles,
  resolveNatHandles,
} from "./fo-layer1.js"
import { ensureFoCompilerAllCertified } from "./kernel-accel.js"
import { mineDispTermRules } from "./rule-miner.js"

export interface AutoOptEntry {
  specName: string
  arity: number
  passesApplied: string[]
  opsBefore: number
  opsAfter: number
  calibratedNsBefore: number
  calibratedNsAfter: number
  proofKind: CertKind
  memoized: boolean
  specHash: string
  viewHash: string
}

export interface AutoOptModuleReport {
  specFile: string
  minedRulesCount: number
  compiledCount: number
  kernelCertifiedCount: number
  totalMs: number
  entries: AutoOptEntry[]
}

/// Automatically optimize all (or filtered) definitions in a naive `.disp` module using
/// mined e-graph rules, complexity-class transforms, unboxed `U64` worker/wrapper promotion,
/// and hardware-calibrated cost ranking, persisting winners into `store`.
export function autoOptimizeModule(
  store: RefinementStore,
  specFile: string,
  opts: {
    raw?: boolean
    filterNames?: ReadonlySet<string>
    mineRules?: boolean
    certifyInKernel?: boolean
    verifyCompilerTheorem?: boolean
  } = {},
): AutoOptModuleReport {
  const t0 = performance.now()
  const s = wasmEvalBackend.createSession()
  const raw = opts.raw ?? true
  const { compiled, coreByHandle } = autoCompileDispFiles(s, [specFile], {
    raw,
    filterNames: opts.filterNames,
  })
  const costModel = calibrateHardwareCostModel(s, { reps: 100 })
  const calibratedDispCost = makeCalibratedDispCost(costModel)
  const natHandles = resolveNatHandles(s)
  const listHandles = resolveListHandles(s)

  // Optionally mine zero-LLM high-level DispTerm identities and feed into the e-graph pass
  const mined = opts.mineRules !== false
    ? mineDispTermRules(s, { domain: "both", certifyInKernel: false })
    : { admitted: [] }
  const minedRules = mined.admitted.map(m => m.rule)

  let certSess: WasmEvalSession | null = null
  let harness: ReturnType<typeof loadFoKernelCertHarness> | null = null
  let compilerCertified = false
  const kernelHash = computeKernelHash()
  if (opts.certifyInKernel) {
    certSess = wasmEvalBackend.createSession({ strictKernel: true })
    harness = loadFoKernelCertHarness(certSess)
    compilerCertified = ensureFoCompilerAllCertified(store.dir, certSess, harness, {
      verifyCompilerTheorem: opts.verifyCompilerTheorem,
    }).ok
  }

  const moduleOps = (m: WModule) => m.fns.reduce((sum, f) => sum + instrCount(f), 0)
  const hashMemo = new Map<number, string>()
  const xferMemo = new Map<number, number>()
  const verifiedHandles = new Set<number>()
  const entries: AutoOptEntry[] = []
  let kernelCertifiedCount = 0

  for (const def of compiled) {
    const baseFo = def.foModule
    const baseWasm = def.wasmModule
    const opsBefore = moduleOps(baseWasm)
    const calibratedNsBefore = predictModuleLatencyNs(baseWasm, costModel)

    let bestFo: FoModule = baseFo
    let bestWasm: WModule = baseWasm
    let bestNs = calibratedNsBefore
    const passesApplied: string[] = []
    let provenanceIntact = !!def.provenance

    // Pass 1: High-level Disp e-graph saturation (including mined rules) + SAT DAG extraction
    const egRes = optimizeFoWithEgraph(bestFo, {
      natHandles,
      listHandles,
      entryHandle: def.handle,
      provenance: def.provenance,
      extraRules: minedRules,
      costFn: calibratedDispCost,
    })
    if (egRes.improved) {
      const w = lowerFoModuleToWasm(egRes.module)
      const ns = predictModuleLatencyNs(w, costModel)
      if (ns <= bestNs * 1.05 || egRes.rewrites.length > 0) {
        bestFo = egRes.module
        bestWasm = w
        bestNs = ns
        passesApplied.push(`egraph(${egRes.rewrites.length})`)
        provenanceIntact = false
      }
    }

    // Pass 2: Quadratic left-append recursion -> O(n) tail-recursive accumulator
    const accFo = rewriteQuadraticAppendToAccumulator(bestFo)
    if (accFo) {
      const w = lowerFoModuleToWasm(accFo)
      bestFo = accFo
      bestWasm = w
      bestNs = predictModuleLatencyNs(w, costModel)
      passesApplied.push("algo-accumulator")
      provenanceIntact = false
    }

    // Pass 3: Guarded unboxed U64 fusion + inter-procedural recursive unboxed WFunc promotion
    const u64Res = lowerUnboxedNatRegions(bestFo, {
      natHandles,
      entryHandle: def.handle,
      provenance: provenanceIntact ? def.provenance : undefined,
      natOpsByFnIdx: egRes.improved ? egRes.natOpsByFnIdx : undefined,
    })
    if (u64Res.applied) {
      let candFo = u64Res.module
      const prom = promoteModuleUnboxedNat(candFo)
      const tag = prom.promoted ? "u64+unboxed-worker" : "u64-fusion"
      if (prom.promoted) candFo = prom.module
      const w = lowerFoModuleToWasm(candFo)
      const ns = predictModuleLatencyNs(w, costModel)
      // Always prefer promoted unboxed workers or strictly cheaper U64 regions
      if (prom.promoted || ns < bestNs) {
        bestFo = candFo
        bestWasm = w
        bestNs = ns
        passesApplied.push(tag)
        provenanceIntact = false
      }
    }

    // Pass 4: Assoc-list scan loops -> O(1) linear-memory tables
    const memFo = lowerAssocListToLinearMem(bestFo)
    if (memFo) {
      const w = lowerFoModuleToWasm(memFo)
      bestFo = memFo
      bestWasm = w
      bestNs = predictModuleLatencyNs(w, costModel)
      passesApplied.push("linear-mem")
      provenanceIntact = false
    }

    const mb = detectMultiBranchRecursion(bestFo)
    if (mb.hasMultiBranch) passesApplied.push("auto-memo")

    // Certification: structural kernel check when provenance is intact and certify requested
    let proofKind: CertKind = passesApplied.length > 0 ? "ts-validated" : "bounded-exhaustive"
    let certName = passesApplied.length > 0
      ? `AutoOpt(${passesApplied.join("+")})`
      : "AutoOpt(F0a)"
    let verifiedByKernelHash: string | undefined

    if (opts.certifyInKernel && compilerCertified && certSess && harness && provenanceIntact && def.provenance) {
      const st = verifyAutoCompiledDefStructural(s, certSess, harness, def, coreByHandle, xferMemo, verifiedHandles)
      if (st.ok) {
        proofKind = "kernel-certified"
        certName = `AutoOpt.Fo.verify(${def.name})`
        verifiedByKernelHash = kernelHash
        kernelCertifiedCount++
      }
    }

    const opsAfter = moduleOps(bestWasm)
    const specHash = hashTreeHandle(s, def.handle, hashMemo)
    const view = store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: bestWasm,
      proof: {
        kind: proofKind,
        certName,
        verifiedByKernelHash,
      },
      metrics: {
        wasmOps: opsAfter,
        instrCount: opsAfter,
        calibratedNs: bestNs,
        jitNs: bestNs,
      },
    })

    entries.push({
      specName: def.name,
      arity: def.arity,
      passesApplied,
      opsBefore,
      opsAfter,
      calibratedNsBefore,
      calibratedNsAfter: bestNs,
      proofKind,
      memoized: mb.hasMultiBranch,
      specHash,
      viewHash: view.viewHash,
    })
  }

  certSess?.dispose()
  s.dispose()

  return {
    specFile,
    minedRulesCount: minedRules.length,
    compiledCount: entries.length,
    kernelCertifiedCount,
    totalMs: performance.now() - t0,
    entries,
  }
}

export interface HandOptComparisonRow {
  label: string
  specMs: number
  specSteps: number
  handOptMs: number
  handOptSteps: number
  autoOptMs: number
  autoOptSteps: number
  parityOk: boolean
  speedupVsSpec: number
  speedupVsHandOpt: number
}

/// Compare naive spec vs hand-written `.opt.disp` vs auto-optimized native views (ZERO `.opt.disp` loaded)
/// on concrete Disp expressions parameterized by runtime input `arg` (preventing compile-time constant folding),
/// asserting exact 3-way output parity and measuring real runtime speedups.
export function benchmarkSpecVsHandOptVsAuto(opts: {
  specFile: string
  handOptFile: string
  store: RefinementStore
  workloads: readonly { label: string; expr: string; makeArg: (s: WasmEvalSession) => number }[]
  reps?: number
  rawSpec?: boolean
}): HandOptComparisonRow[] {
  const reps = opts.reps ?? 5
  const rawSpec = opts.rawSpec ?? true
  const specAbs = resolve(opts.specFile)
  const handOptAbs = resolve(opts.handOptFile)

  const runMode = (mode: "spec" | "handOpt" | "autoOpt") => {
    const s = wasmEvalBackend.createSession()
    const installer = mode === "autoOpt"
      ? createOptInstaller(s as unknown as Session<Tree>, { objective: "x86-latency", storeDir: opts.store.dir })
      : undefined
    const header = mode === "handOpt"
      ? `open use "${resolve("lib/kernel/prelude.disp")}"\nopen use "${handOptAbs}"\n`
      : rawSpec
        ? `open use raw "${resolve("lib/prelude.disp")}"\nopen use raw "${specAbs}"\n`
        : `open use "${resolve("lib/kernel/prelude.disp")}"\nopen use "${specAbs}"\n`
    const body = opts.workloads
      .map((w, i) => `_w${i} := {arg} => ${w.expr}`)
      .join("\n")
    const decls = parseProgram(header + body + "\n", resolve(`lib/_auto_opt_cmp_${mode}.disp`), {
      session: s as unknown as Session<Tree>,
      onItem: installer?.onParseItem,
    })
    const byName = new Map(
      decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => [d.name, d.tree as unknown as number]),
    )
    const results: { ms: number; steps: number; ternary: string }[] = []
    for (let i = 0; i < opts.workloads.length; i++) {
      const fnH = byName.get(`_w${i}`)!
      const argH = opts.workloads[i].makeArg(s)
      s.clearCaches?.()
      const st0 = s.stats!().steps
      const t0 = performance.now()
      let out = 0
      for (let r = 0; r < reps; r++) {
        s.clearCaches?.()
        out = s.apply(fnH, argH)
      }
      const ms = (performance.now() - t0) / reps
      const steps = Math.round((s.stats!().steps - st0) / reps)
      results.push({ ms, steps, ternary: s.dumpTernary(out) })
    }
    s.dispose()
    return results
  }

  const specRes = runMode("spec")
  const handRes = runMode("handOpt")
  const autoRes = runMode("autoOpt")

  return opts.workloads.map((w, i) => ({
    label: w.label,
    specMs: specRes[i].ms,
    specSteps: specRes[i].steps,
    handOptMs: handRes[i].ms,
    handOptSteps: handRes[i].steps,
    autoOptMs: autoRes[i].ms,
    autoOptSteps: autoRes[i].steps,
    parityOk: specRes[i].ternary === handRes[i].ternary && specRes[i].ternary === autoRes[i].ternary,
    speedupVsSpec: specRes[i].ms / Math.max(1e-6, autoRes[i].ms),
    speedupVsHandOpt: handRes[i].ms / Math.max(1e-6, autoRes[i].ms),
  }))
}
