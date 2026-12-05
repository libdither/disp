// Profile-Guided Proof-Checking & Test-Suite Accelerator.
//
// Profiles real cold Disp proof-checking / typechecking workloads via `wasm-eval`'s live
// call & step profiler, persists the hotspot profile to `.disp-cache/profiles.json`,
// targets the top hot kernel + stdlib definitions for auto-compilation and (optional)
// `strictKernel` certification into `RefinementStore`, and benchmarks cold proof checking
// before vs after installing those native views.

import { join, resolve } from "node:path"
import { parseProgram } from "../../../src/compile.js"
import { verifiedModules } from "../../../src/elab/state.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import { wasmEvalBackend } from "../../../src/eval/wasm-eval.js"
import {
  DEFAULT_PROFILE_CACHE_PATH,
  loadProfileCache,
  mergeProfileSnapshot,
  rankHotDefsFromProfile,
  type RankedHotDef,
} from "../../../src/opt/profile-cache.js"
import {
  RefinementStore,
  computeKernelHash,
  hashTreeHandle,
  type CertKind,
} from "../../../src/opt/store.js"
import { createOptInstaller } from "../../../src/run.js"
import {
  autoCompileDispFiles,
  loadFoKernelCertHarness,
  verifyAutoCompiledDefStructural,
} from "./auto-compile.js"
import { calibrateHardwareCostModel, predictModuleLatencyNs } from "./cost-model.js"
import {
  BREAK_EVEN_KERNEL_HELPERS,
  F0B_CERTIFIABLE_KERNEL_HELPERS,
  ensureFoCompilerAllCertified,
  type ProfiledHotDef,
} from "./kernel-accel.js"

/// Default candidate source files scanned when compiling profiled proof-checking hotspots.
export const PROOF_HOTSPOT_SOURCE_FILES = [
  "lib/kernel/engine/val.disp",
  "lib/kernel/engine/eval.disp",
  "lib/kernel/engine/base_steps.disp",
  "lib/kernel/engine/cases.disp",
  "lib/nat.disp",
  "lib/list.disp",
] as const

export interface ProofProfileReport {
  targetFile: string
  workloadName: string
  wallMs: number
  totalSteps: number
  profiledDefs: number
  counts: Map<string, ProfiledHotDef>
  topHot: RankedHotDef[]
}

/// Profile a real cold proof-checking / typechecking workload (`targetFile`), recording exact
/// per-definition call counts and inclusive/self reduction steps into `profilePath`.
export function profileProofWorkload(
  targetFile: string,
  opts: {
    workloadName?: string
    profilePath?: string
    topN?: number
  } = {},
): ProofProfileReport {
  const workloadName = opts.workloadName ?? `proof:${targetFile}`
  const profilePath = opts.profilePath ?? DEFAULT_PROFILE_CACHE_PATH
  const topN = opts.topN ?? 20

  const s = wasmEvalBackend.createSession()
  const centres: { name: string; id: number }[] = []
  const byName = new Map<string, number>()
  const prevVerify = process.env.DISP_VERIFY_CACHE
  const savedVerified = [...verifiedModules]
  process.env.DISP_VERIFY_CACHE = "0"
  verifiedModules.clear()

  const st0 = s.stats!().steps
  const t0 = performance.now()
  try {
    parseProgram(`open use "${resolve(targetFile)}"\n`, resolve("_proof_profile_driver.disp"), {
      session: s as unknown as Session<Tree>,
      onItem: item => {
        if (!item.name || byName.has(item.name)) return
        const id = centres.length
        byName.set(item.name, id)
        centres.push({ name: item.name, id })
        s.profileLabel?.(item.tree as unknown as number, id, item.arity ?? 1)
      },
    })
  } finally {
    if (prevVerify === undefined) delete process.env.DISP_VERIFY_CACHE
    else process.env.DISP_VERIFY_CACHE = prevVerify
    verifiedModules.clear()
    for (const m of savedVerified) verifiedModules.add(m)
  }
  const wallMs = performance.now() - t0
  const totalSteps = s.stats!().steps - st0
  const flat = s.profileReport?.() ?? []
  s.dispose()

  const counts = new Map<string, ProfiledHotDef>()
  for (const { name, id } of centres) {
    const inclusiveSteps = flat[4 * id] ?? 0
    const selfSteps = flat[4 * id + 1] ?? 0
    const hits = flat[4 * id + 2] ?? 0
    const misses = flat[4 * id + 3] ?? 0
    const calls = hits + misses
    if (calls > 0 || inclusiveSteps > 0) {
      counts.set(name, { calls, inclusiveSteps, selfSteps })
    }
  }

  const cacheData = mergeProfileSnapshot(workloadName, counts, profilePath)
  const topHot = rankHotDefsFromProfile(cacheData).slice(0, topN)

  return {
    targetFile,
    workloadName,
    wallMs,
    totalSteps,
    profiledDefs: counts.size,
    counts,
    topHot,
  }
}

export interface ProfileGuidedPopulateReport {
  targetedNames: string[]
  compiledCount: number
  kernelCertifiedCount: number
  compileMs: number
  entries: {
    name: string
    arity: number
    ops: number
    calibratedNs: number
    proofKind: CertKind
    specHash: string
    viewHash: string
  }[]
}

/// Auto-compile (and optionally kernel-certify) the top profiled hot definitions driving
/// proof-checking time and persist them into `store`.
export function populateProfileGuidedProofViews(
  store: RefinementStore,
  opts: {
    profile?: ProofProfileReport
    profilePath?: string
    sourceFiles?: readonly string[]
    maxHotDefs?: number
    /// Maximum Wasm instruction count for a single installed view (avoids multi-second Cranelift JIT compile overhead on monolithic wrappers; default: 2600).
    maxOpsPerView?: number
    /// Maximum number of large (`> 1000` ops) outer-stepper views to install (e.g. `run_dispatch` + `run_step` + `advance_ev`; default: 3).
    maxLargeViews?: number
    certifyInKernel?: boolean
    verifyCompilerTheorem?: boolean
    strictOnly?: boolean
  } = {},
): ProfileGuidedPopulateReport {
  const t0 = performance.now()
  const maxHotDefs = opts.maxHotDefs ?? 30
  const maxOpsPerView = opts.maxOpsPerView ?? 6000
  const maxLargeViews = opts.maxLargeViews ?? 3
  const profilePath = opts.profilePath ?? join(store.dir, "..", "profiles.json")
  const ranked: RankedHotDef[] = opts.profile
    ? opts.profile.topHot
    : rankHotDefsFromProfile(loadProfileCache(profilePath))
  const rankedByName = new Map(ranked.map(r => [r.name, r]))

  const targetSet = new Set<string>([
    ...F0B_CERTIFIABLE_KERNEL_HELPERS,
    ...BREAK_EVEN_KERNEL_HELPERS,
  ])
  for (const h of ranked.slice(0, maxHotDefs)) {
    targetSet.add(h.name)
  }

  const files = [...(opts.sourceFiles ?? PROOF_HOTSPOT_SOURCE_FILES)]
  const s = wasmEvalBackend.createSession()
  const { compiled: rawCompiled, coreByHandle } = autoCompileDispFiles(s, files, {
    raw: true,
    filterNames: targetSet,
  })

  // Apply JIT compile-cost budget: keep compact hot helpers (`<= 1000` ops) plus at most
  // `maxLargeViews` large (`1000 < ops <= maxOpsPerView`) outer steppers ranked by total `inclusiveSteps`
  // (picks the highest-leverage outer loop like `run_dispatch` without paying 9x Cranelift compile cost).
  const smallDefs = rawCompiled.filter(d => d.ops <= 1000)
  const largeDefs = rawCompiled
    .filter(d => d.ops > 1000 && d.ops <= maxOpsPerView)
    .sort((a, b) => (rankedByName.get(b.name)?.inclusiveSteps ?? 0) - (rankedByName.get(a.name)?.inclusiveSteps ?? 0))
    .slice(0, maxLargeViews)
  const compiled = [...smallDefs, ...largeDefs]

  const certVerdicts = new Map<string, boolean>()
  const kernelHash = computeKernelHash()
  if (opts.certifyInKernel) {
    const certSess = wasmEvalBackend.createSession({ strictKernel: true })
    const harness = loadFoKernelCertHarness(certSess)
    const comp = ensureFoCompilerAllCertified(store.dir, certSess, harness, {
      verifyCompilerTheorem: opts.verifyCompilerTheorem,
    })
    if (comp.ok) {
      const xferMemo = new Map<number, number>()
      const verifiedHandles = new Set<number>()
      for (const def of compiled) {
        if (!def.provenance) continue
        const st = verifyAutoCompiledDefStructural(s, certSess, harness, def, coreByHandle, xferMemo, verifiedHandles)
        if (st.ok) certVerdicts.set(def.name, true)
      }
    }
    certSess.dispose()
  }

  const costModel = calibrateHardwareCostModel(s, { reps: 100 })
  const hashMemo = new Map<number, string>()
  const entries: ProfileGuidedPopulateReport["entries"] = []
  let kernelCertifiedCount = 0

  for (const def of compiled) {
    const isCert = certVerdicts.get(def.name) === true
    if (opts.strictOnly && !isCert) continue
    const proofKind: CertKind = isCert ? "kernel-certified" : "bounded-exhaustive"
    if (isCert) kernelCertifiedCount++
    const calibratedNs = predictModuleLatencyNs(def.wasmModule, costModel)
    const specHash = hashTreeHandle(s, def.handle, hashMemo)
    const view = store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: {
        kind: proofKind,
        certName: isCert
          ? `ProfileGuided.Fo.verify(${def.name})`
          : `ProfileGuided.F0a(${def.name})`,
        verifiedByKernelHash: isCert ? kernelHash : undefined,
      },
      metrics: {
        wasmOps: def.ops,
        instrCount: def.ops,
        calibratedNs,
        jitNs: calibratedNs,
      },
    })
    entries.push({
      name: def.name,
      arity: def.arity,
      ops: def.ops,
      calibratedNs,
      proofKind,
      specHash,
      viewHash: view.viewHash,
    })
  }
  s.dispose()

  return {
    targetedNames: [...targetSet],
    compiledCount: entries.length,
    kernelCertifiedCount,
    compileMs: performance.now() - t0,
    entries,
  }
}

export interface ProofAccelBenchReport {
  targetFile: string
  strictKernel: boolean
  baselineMs: number
  baselineSteps: number
  acceleratedMs: number
  acceleratedSteps: number
  speedup: number
  stepReductionPct: number
  morphismsInstalled: number
  morphismHits: number
}

/// Cold-check `targetFile` without vs with profile-guided views installed from `store`,
/// reporting exact wall-clock speedup and reduction-step drop.
export function benchmarkProofCheckingAcceleration(
  targetFile: string,
  store: RefinementStore,
  opts: { strictKernel?: boolean; warmKernel?: boolean } = {},
): ProofAccelBenchReport {
  const strictKernel = opts.strictKernel ?? false
  const warmKernel = opts.warmKernel ?? true
  const prevVerify = process.env.DISP_VERIFY_CACHE
  const savedVerified = [...verifiedModules]
  const absTarget = resolve(targetFile)

  const runOnce = (withStore: boolean) => {
    const s = wasmEvalBackend.createSession({ strictKernel })
    process.env.DISP_VERIFY_CACHE = "0"
    verifiedModules.clear()
    const installer = withStore
      ? createOptInstaller(s as unknown as Session<Tree>, {
          objective: "x86-latency",
          storeDir: store.dir,
          requireKernelHash: strictKernel ? computeKernelHash() : undefined,
        })
      : undefined
    if (warmKernel) {
      // Load kernel prelude once (amortizing kernel elaboration & JIT compile across the session,
      // matching how `disp.test.ts` and multi-file checks reuse one kernel session).
      parseProgram(`open use "${resolve("lib/kernel/prelude.disp")}"\n`, resolve("_proof_accel_prelude.disp"), {
        session: s as unknown as Session<Tree>,
        onItem: installer?.onParseItem,
      })
      verifiedModules.delete(absTarget)
      s.clearCaches?.()
    }
    const hits0 = s.wasmCounters().morphismHits
    const st0 = s.stats!().steps
    const t0 = performance.now()
    parseProgram(`open use "${absTarget}"\n`, resolve("_proof_accel_bench.disp"), {
      session: s as unknown as Session<Tree>,
      onItem: installer?.onParseItem,
    })
    const ms = performance.now() - t0
    const steps = s.stats!().steps - st0
    const counters = s.wasmCounters()
    const installed = counters.morphisms
    const hits = counters.morphismHits - hits0
    s.dispose()
    return { ms, steps, installed, hits }
  }

  let base: ReturnType<typeof runOnce>
  let accel: ReturnType<typeof runOnce>
  try {
    base = runOnce(false)
    accel = runOnce(true)
  } finally {
    if (prevVerify === undefined) delete process.env.DISP_VERIFY_CACHE
    else process.env.DISP_VERIFY_CACHE = prevVerify
    verifiedModules.clear()
    for (const m of savedVerified) verifiedModules.add(m)
  }

  return {
    targetFile,
    strictKernel,
    baselineMs: base.ms,
    baselineSteps: base.steps,
    acceleratedMs: accel.ms,
    acceleratedSteps: accel.steps,
    speedup: base.ms / Math.max(1e-6, accel.ms),
    stepReductionPct: base.steps > 0 ? ((base.steps - accel.steps) / base.steps) * 100 : 0,
    morphismsInstalled: accel.installed,
    morphismHits: accel.hits,
  }
}
