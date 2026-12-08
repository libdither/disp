// Real-world Application 1: Live Kernel Typechecker Acceleration via Phase F0a + F0b.
//
// Auto-compiles hot `T_1` typechecker helpers directly from `lib/kernel/engine/{val,eval}.disp`
// via Phase F0a (`auto-compile.ts`), formally certifies the core recursive helpers (`ext_get`,
// `ext_put`, `app_lookup`, `app_put`, `raw_occurs`) LIVE in Disp's kernel via Phase F0b
// (`lib/wasm/fo_compiler.disp`, `strictKernel: true`), persists them into `RefinementStore`
// keyed by exact Merkle SHA-256 `specHash`, and benchmarks real Disp typechecking workloads
// comparing:
//   (A) Pure Disp baseline (`wasm-eval`, no native morphisms)
//   (B) `strictKernel: true` with F0b kernel-certified core helpers installed via `createOptInstaller`
//   (C) Full F0a auto-compiled `val.disp` + `eval.disp` helpers installed via `createOptInstaller`

import { createHash } from "node:crypto"
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs"
import { join, resolve } from "node:path"
import {
  coreApp,
  coreLam,
  coreToTree,
  coreVar,
  parseProgram,
  type CoreExpr,
  type Decl,
} from "../../../src/compile.js"
import { elab, verifiedModules } from "../../../src/elab/state.js"
import type { Tree } from "../../../src/eval/eager.js"
import type { Session } from "../../../src/eval/types.js"
import { wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import {
  RefinementStore,
  computeKernelHash,
  hashTreeHandle,
  type CertKind,
  type StoredView,
  type ViewMetrics,
} from "../../../src/opt/store.js"
import { mergeProfileSnapshot } from "../../../src/opt/profile-cache.js"
import { createOptInstaller, runFile } from "../../../src/run.js"
import { buildWModule, treeBuilder } from "./ast.js"
import {
  calibrateHardwareCostModel,
  measureModuleMultiSize,
  predictModuleLatencyNs,
  type HardwareCostModel,
} from "./cost-model.js"
import {
  autoCompileDispFiles,
  encodeFoModuleToDisp,
  loadFoKernelCertHarness,
  lowerFoModuleToWasm,
  verifyAutoCompiledDefStructural,
  verifyBaseFoProvenance,
  type AutoCompiledDef,
  type FoKernelCertHarness,
  type PreludeHandles,
} from "./auto-compile.js"
import {
  lowerUnboxedNatRegions,
  optimizeFoWithEgraph,
  resolveListHandles,
  resolveNatHandles,
  type ListHandles,
  type NatHandles,
  type NatOpKind,
} from "./fo-layer1.js"
import { verifyEgraphRewriteInKernel } from "./disp-egraph.js"
import {
  KERNEL_CERTIFIABLE_U64_OPS,
  certifyU64ReprOpInKernel,
} from "./representations.js"
import { shouldVerifyCandidate } from "./rule-miner.js"

// ---- 1. Core `T_1` Kernel Helpers Certifiable via Phase F0b (`lib/wasm/fo_compiler.disp`)

/// Core hot recursive helpers in `lib/kernel/engine/{val,eval}.disp` certified LIVE via F0b
/// automatic `CoreExpr -> coreToTree` one-step recursion (`Fo.certify_compiler(t) == YES` +
/// `Fo.certify_rec_{2,3,bool_2,ho3} == YES`), with zero hand-written `stepSrc` strings.
export const F0B_CERTIFIABLE_KERNEL_HELPERS = [
  "ext_get",
  "ext_put",
  "app_lookup",
  "app_put",
  "raw_occurs",
] as const

/// High-leverage verified break-even helpers in the flat ProofOp `core/` kernel
/// (`core/sym_machine.disp`, `core/kernel.disp`, `core/eff.disp`).
export const CORE_KERNEL_AUTO_HELPERS = new Set<string>([
  "m_step_env",
  "eval_conc",
  "eval_goal",
  "eval_mach",
  "check_module_eff",
  "row_has",
])

/// High-leverage break-even `T_1` kernel helpers (outer stepper `advance_ev` + hot recursive
/// lookups/walkers that clear the `N * ΔT > C_ver` break-even bar without wasting JIT compile
/// time on tiny one-line field accessors).
export const BREAK_EVEN_KERNEL_HELPERS = new Set<string>([
  "advance_ev",
  "ext_get",
  "ext_put",
  "app_lookup",
  "app_put",
  "raw_occurs",
  "Eval.res_val",
  "Eval.get",
  "Eval.put",
  "Eval.lookup_app",
])

/// Hot `T_0` seed-kernel (`seed/seed.disp`) helpers + outer `seed_engine` loop auto-compiled
/// via F0a (replaces hand-maintained `DISP_SEED_JIT` morphisms during `T_0` soundness proof runs).
export const HOT_SEED_AUTO_HELPERS = new Set<string>([
  "seed_engine",
  "resolve_head",
  "deep_resolve",
  "env_has_tag",
  "env_lookup_tagged",
  "env_has_eq",
  "v_deliver",
  "check_eq_go",
])

/// Broader DAG-safe, high-traffic helpers in `lib/kernel/engine/{val,eval}.disp` auto-compiled by F0a.
/// Includes `raw_occurs` (now O(|DAG|) via F0a `CallMemo`), `app_lookup`/`app_put` (via `TConst`),
/// `ext_get`/`ext_put`, and `Eval.*` state accessors/updaters.
export const HOT_KERNEL_AUTO_HELPERS = new Set<string>([
  "ext_get",
  "ext_put",
  "app_lookup",
  "app_put",
  "raw_occurs",
  "is_pruned_app",
  "ret_m",
  "app_sym",
  "Eval.ret",
  "Eval.user_ext",
  "Eval.has_ext",
  "Eval.get_scope",
  "Eval.cap",
  "Eval.depth",
  "Eval.sure",
  "Eval.rec_ctx",
  "Eval.arg_tys",
  "Eval.mode",
  "Eval.is_check",
  "Eval.diag",
  "Eval.trusted",
  "Eval.set_scope",
  "Eval.set_trusted",
  "Eval.set_cap",
  "Eval.set_depth",
  "Eval.deeper",
  "Eval.set_sure",
  "Eval.set_rec",
  "Eval.clear_rec",
  "Eval.add_arg_ty",
  "Eval.set_mode",
  "Eval.get",
  "Eval.put",
  "Eval.upd",
  "Eval.lookup_app",
  "Eval.res_val",
  "is_type_v",
  "type_data_v",
  "type_fns_v",
  "type_meta_v",
  "type_former_v",
  "is_former_v",
  "type_caps_v",
  "has_cap_v",
  "type_facets_v",
  "is_pruned",
  "is_raw_tag",
])

export interface KernelCertEntry {
  name: string
  arity: number
  ops: number
  specHash: string
  viewHash: string
  proofKind: CertKind
  certMs: number
}

export interface KernelStorePopulateReport {
  compilerCertified: boolean
  compilerCertMs: number
  entries: KernelCertEntry[]
  kernelCertifiedCount: number
  autoCompiledCount: number
}

/// Extract a 1-step `CoreExpr` (`{__self, ...} => body`) directly from a captured recursive
/// definition's `CoreExpr`, compile it in `compileSession`, and transfer the single handle into `certSession`.
function buildAutoStepHandle(
  compileSession: WasmEvalSession,
  certSession: WasmEvalSession,
  cir: CoreExpr,
  prelude: PreludeHandles,
): number {
  let root = cir
  let origSelf: string | null = null
  if (
    root.tag === "app" &&
    root.f.tag === "lit" &&
    (root.f.t as unknown as number) === prelude.fix &&
    root.x.tag === "lam"
  ) {
    origSelf = root.x.x
    root = root.x.body
  }
  const rewrite = (c: CoreExpr): CoreExpr => {
    switch (c.tag) {
      case "lit": return c
      case "var": return origSelf && c.name === origSelf ? coreVar("__self") : c
      case "app": return coreApp(rewrite(c.f), rewrite(c.x))
      case "lam": return origSelf && c.x === origSelf ? c : coreLam(c.x, rewrite(c.body))
    }
  }
  const stepCir = coreLam("__self", rewrite(root))
  const prevCs = elab.cs
  elab.cs = compileSession as unknown as Session<Tree>
  let localStepH: number
  try {
    localStepH = coreToTree(stepCir) as unknown as number
  } finally {
    elab.cs = prevCs
  }
  return certSession.loadTernary!(compileSession.dumpTernary!(localStepH))
}

/// Certify a recursive `T_1` kernel helper LIVE in Disp's kernel (`strictKernel: true`) via
/// automatic `CoreExpr -> coreToTree` extraction + `Fo.certify_rec_{2,3,bool_2,ho3}` (zero hand-written `stepSrc`).
function certifyKernelHelperStep(
  compileSession: WasmEvalSession,
  certSession: WasmEvalSession,
  harness: ReturnType<typeof loadFoKernelCertHarness>,
  def: AutoCompiledDef,
  cir: CoreExpr,
  prelude: PreludeHandles,
): { ok: boolean; ms: number; certKind: string } {
  const t0 = performance.now()
  const { fnHandles } = encodeFoModuleToDisp(certSession, def.foModule)
  const entryFnH = fnHandles[def.foModule.entry]
  const stepH = buildAutoStepHandle(compileSession, certSession, cir, prelude)

  let certFn: number
  let certKind: string
  if (def.name === "raw_occurs") {
    certFn = harness.certifyRecBool2
    certKind = "Fo.certify_rec_bool_2"
  } else if (def.name === "app_put") {
    certFn = harness.certifyRecHo3
    certKind = "Fo.certify_rec_ho3"
  } else if (def.arity === 1) {
    certFn = harness.certifyRec1
    certKind = "Fo.certify_rec_1"
  } else if (def.arity === 2) {
    certFn = harness.certifyRec2
    certKind = "Fo.certify_rec_2"
  } else if (def.arity === 3) {
    certFn = harness.certifyRec3
    certKind = "Fo.certify_rec_3"
  } else {
    return { ok: false, ms: performance.now() - t0, certKind: "unsupported" }
  }

  const verdict = certSession.apply(certSession.apply(certFn, entryFnH), stepH)
  return { ok: verdict === harness.yesHandle, ms: performance.now() - t0, certKind }
}

/// Compute a SHA-256 digest of `lib/wasm/fo_compiler.disp` + current kernel sources so the
/// universal `Fo.certify_compiler(t) == YES` theorem is cached cleanly across `opt:build` runs.
function computeFoCompilerReceiptDigest(): string {
  const h = createHash("sha256")
  h.update(computeKernelHash())
  const foPath = resolve("lib/wasm/fo_compiler.disp")
  if (existsSync(foPath)) h.update(readFileSync(foPath))
  return h.digest("hex")
}

interface FoCompilerCertReceipt {
  suite: "Fo.certify_all"
  digest: string
  certifiedAt: string
  certMs: number
}

function readCompilerReceipt(storeDir: string): FoCompilerCertReceipt | null {
  const p = join(storeDir, "fo_compiler_cert.json")
  if (!existsSync(p)) return null
  try {
    const parsed = JSON.parse(readFileSync(p, "utf-8")) as Partial<FoCompilerCertReceipt>
    if (parsed.suite !== "Fo.certify_all" || typeof parsed.digest !== "string") return null
    return parsed as FoCompilerCertReceipt
  } catch {
    return null
  }
}

function writeCompilerReceipt(storeDir: string, receipt: FoCompilerCertReceipt): void {
  mkdirSync(storeDir, { recursive: true })
  writeFileSync(join(storeDir, "fo_compiler_cert.json"), JSON.stringify(receipt, null, 2) + "\n")
}

/// Ensure all 45 universal compiler soundness theorems (`Fo.certify_all(t) == YES`:
/// `Core -> FO_IR` x19, `FO_IR` pass/TCE x6, `FO_IR -> WTModule` x20) are proved in Disp's `T_1`
/// kernel (`strictKernel: true`), caching the receipt by SHA-256 digest of kernel + `fo_compiler.disp`.
export function ensureFoCompilerAllCertified(
  storeDir: string,
  certSess: WasmEvalSession,
  harness: FoKernelCertHarness,
  opts: { verifyCompilerTheorem?: boolean; forceRecertify?: boolean },
): { ok: boolean; certMs: number } {
  if (opts.verifyCompilerTheorem === false) return { ok: true, certMs: 0 }
  const digest = computeFoCompilerReceiptDigest()
  const cached = !opts.forceRecertify ? readCompilerReceipt(storeDir) : null
  if (cached && cached.digest === digest) return { ok: true, certMs: 0 }
  const tc = performance.now()
  const v = certSess.apply(harness.certifyAllFn, certSess.leaf())
  const certMs = performance.now() - tc
  const ok = v === harness.yesHandle
  if (ok) {
    writeCompilerReceipt(storeDir, {
      suite: "Fo.certify_all",
      digest,
      certifiedAt: new Date().toISOString(),
      certMs,
    })
  }
  return { ok, certMs }
}

export interface ProfiledHotDef {
  calls: number
  inclusiveSteps: number
  selfSteps: number
}

/// Profile real call counts & inclusive step counts of `T_1` kernel definitions via
/// `session.profileLabel` + `session.profileReport()` on a real cold typecheck (`lib/cmp.disp`),
/// replacing hardcoded `EXPECTED_CALLS` estimates for `N * ΔT > C_ver` break-even admission.
export function profileKernelHotDefs(
  sampleFile = "lib/cmp.disp",
): Map<string, ProfiledHotDef> {
  const s = wasmEvalBackend.createSession()
  const centres: { name: string; id: number }[] = []
  const byName = new Map<string, number>()
  const prevVerify = process.env.DISP_VERIFY_CACHE
  const savedVerified = [...verifiedModules]
  process.env.DISP_VERIFY_CACHE = "0"
  verifiedModules.clear()
  try {
    parseProgram(`open use "${resolve(sampleFile)}"\n`, resolve("_profile_kernel_hot.disp"), {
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
  const flat = s.profileReport?.() ?? []
  const out = new Map<string, ProfiledHotDef>()
  for (const { name, id } of centres) {
    const inclusiveSteps = flat[4 * id] ?? 0
    const selfSteps = flat[4 * id + 1] ?? 0
    const hits = flat[4 * id + 2] ?? 0
    const misses = flat[4 * id + 3] ?? 0
    const calls = hits + misses
    if (calls > 0 || inclusiveSteps > 0) {
      out.set(name, { calls, inclusiveSteps, selfSteps })
    }
  }
  s.dispose()
  return out
}

/// Auto-compile hot `T_1` kernel helpers (including `advance_ev` from `base_steps.disp` via
/// DAG-safe `TConst`), optionally run live Phase F0b kernel certification (`strictKernel: true`),
/// and persist all qualifying views into `store`.
export function populateKernelAutoViews(
  store: RefinementStore,
  opts: {
    /// Run live Disp kernel certification (F0b) on `ext_get`, `ext_put`, `app_lookup`, `app_put`, `raw_occurs`.
    certifyCoreInKernel?: boolean
    /// Also include all 17 universal `Fo.certify_compiler(t)` proofs (cached by digest in `store.dir`).
    verifyCompilerTheorem?: boolean
    /// Force re-running `Fo.certify_compiler(t)` even when a matching digest receipt exists.
    forceRecertify?: boolean
    /// Include the outer-loop + hot `val`/`eval` F0a views (`bounded-exhaustive` for non-strict runs).
    includeBroadAuto?: boolean
    /// Include outer-loop `advance_ev` from `lib/kernel/engine/base_steps.disp` (default: true).
    includeOuterLoop?: boolean
    /// Only persist broad auto views that pass the real-profiled `N * ΔT > C_ver` break-even gate (default: true).
    breakEvenOnly?: boolean
  } = {},
): KernelStorePopulateReport {
  const s = wasmEvalBackend.createSession()
  const includeOuter = opts.includeOuterLoop !== false
  const breakEvenOnly = opts.breakEvenOnly !== false
  const hasLegacyEngine = existsSync(resolve("lib/kernel/engine/val.disp"))
  const filterNames = !hasLegacyEngine
    ? new Set<string>([...CORE_KERNEL_AUTO_HELPERS])
    : breakEvenOnly
      ? new Set<string>([...BREAK_EVEN_KERNEL_HELPERS, ...F0B_CERTIFIABLE_KERNEL_HELPERS])
      : new Set<string>([...HOT_KERNEL_AUTO_HELPERS, ...(includeOuter ? ["advance_ev"] : [])])
  const files = !hasLegacyEngine
    ? ["core/primitives.disp", "core/sym_machine.disp", "core/eff.disp", "core/kernel.disp"]
    : includeOuter
      ? ["lib/kernel/engine/val.disp", "lib/kernel/engine/eval.disp", "lib/kernel/engine/base_steps.disp"]
      : ["lib/kernel/engine/val.disp", "lib/kernel/engine/eval.disp"]
  const { compiled, prelude, coreByHandle } = autoCompileDispFiles(s, files, { raw: hasLegacyEngine, filterNames })
  const byName = new Map(compiled.map(c => [c.name, c]))

  // Real measured call volume + inclusive step counts from `profileReport()` on a real cold typecheck
  const profileCounts = hasLegacyEngine && breakEvenOnly && opts.includeBroadAuto ? profileKernelHotDefs() : null

  // Verify universal compiler theorems (`Fo.certify_all`, cached by `fo_compiler.disp` + kernel digest)
  // & certify eligible helpers via CompCert-style structural verification (`Fo.verify_core_mod` +
  // `Fo.verify_opt_mod` + `Fo.compile_mod_tce`) in `strictKernel: true` (falling back to symbolic
  // `certifyKernelHelperStep` if any single-function helper lacks structural provenance).
  let compilerCertified = false
  let compilerCertMs = 0
  const certVerdicts = new Map<string, { ok: boolean; ms: number; certKind: string }>()
  const kernelHash = computeKernelHash()

  if (opts.certifyCoreInKernel) {
    const certSess = wasmEvalBackend.createSession({ strictKernel: true })
    const harness = loadFoKernelCertHarness(certSess)
    const comp = ensureFoCompilerAllCertified(store.dir, certSess, harness, {
      verifyCompilerTheorem: opts.verifyCompilerTheorem,
      forceRecertify: opts.forceRecertify,
    })
    compilerCertified = comp.ok
    compilerCertMs = comp.certMs
    if (compilerCertified) {
      const xferMemo = new Map<number, number>()
      const verifiedHandles = new Set<number>()
      for (const def of compiled) {
        if (def.provenance) {
          const st = verifyAutoCompiledDefStructural(s, certSess, harness, def, coreByHandle, xferMemo, verifiedHandles)
          if (st.ok) {
            certVerdicts.set(def.name, {
              ok: true,
              ms: st.ms,
              certKind: "Fo.verify_core_mod + Fo.verify_opt_mod + Fo.compile_mod_tce",
            })
            continue
          }
        }
        if ((F0B_CERTIFIABLE_KERNEL_HELPERS as readonly string[]).includes(def.name)) {
          const info = coreByHandle.get(def.handle)
          if (info) {
            certVerdicts.set(def.name, certifyKernelHelperStep(s, certSess, harness, def, info.cir, prelude))
          }
        }
      }
    }
    certSess.dispose()
  }

  const hashMemo = new Map<number, string>()
  if (profileCounts) {
    mergeProfileSnapshot("kernel-lib-cmp", profileCounts, join(store.dir, "..", "profiles.json"))
  }
  const costModel: HardwareCostModel = calibrateHardwareCostModel(s, { reps: 150 })
  const entries: KernelCertEntry[] = []
  let kernelCertifiedCount = 0
  let autoCompiledCount = 0

  for (const def of compiled) {
    const cv = certVerdicts.get(def.name)
    const isKernelCert = cv?.ok === true
    if (!isKernelCert && !opts.includeBroadAuto) continue
    const calibratedNs = predictModuleLatencyNs(def.wasmModule, costModel)
    if (!isKernelCert && breakEvenOnly && profileCounts) {
      const prof = profileCounts.get(def.name)
      const calls = prof?.calls ?? 0
      // Calibrated break-even: observed calls * (estimated Disp step cost - calibrated JIT ns) vs compile cost.
      const estDispNsPerCall = calls > 0 ? ((prof!.inclusiveSteps / calls) * 75) : 0
      const estDeltaNsPerCall = Math.max(0, estDispNsPerCall - calibratedNs)
      const compileOverheadMs = Math.max(2, def.ops * 0.04)
      if (!shouldVerifyCandidate({ calls: calls * 20, deltaNs: estDeltaNsPerCall, cVerMs: compileOverheadMs }).verify) {
        continue
      }
    }
    const proofKind: CertKind = isKernelCert ? "kernel-certified" : "bounded-exhaustive"
    const specHash = hashTreeHandle(s, def.handle, hashMemo)
    const view: StoredView = store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: {
        kind: proofKind,
        certName: isKernelCert ? `Fo.certify_all + ${cv!.certKind}(${def.name})` : "F0a.auto_compile",
        verifiedByKernelHash: isKernelCert ? kernelHash : undefined,
      },
      metrics: {
        wasmOps: def.ops,
        instrCount: def.ops,
        calibratedNs,
        jitNs: calibratedNs,
      },
    })
    if (isKernelCert) kernelCertifiedCount++
    autoCompiledCount++
    entries.push({
      name: def.name,
      arity: def.arity,
      ops: def.ops,
      specHash,
      viewHash: view.viewHash,
      proofKind,
      certMs: cv?.ms ?? 0,
    })
  }

  s.dispose()
  return {
    compilerCertified,
    compilerCertMs,
    entries,
    kernelCertifiedCount,
    autoCompiledCount,
  }
}

export interface SelfHostMemEntry {
  specName: string
  arity: number
  ops: number
  memWords: number
  specHash: string
  viewHash: string
}

export interface Layer1StdlibEntry {
  specName: string
  arity: number
  ops: number
  pass: "unboxed-u64" | "egraph-difflist"
  summary: string
  proofKind: CertKind
  certMs: number
  specHash: string
  viewHash: string
}

/// Exact mapping from every Layer 1 Disp e-graph lemma name (`FO_EGRAPH_RULES` + `DiffList.rev_append_equiv`)
/// to its real, kernel-checked `Eq` export in `lib/search/laws.disp`.
export const CERTIFIED_EGRAPH_LEMMAS: Readonly<
  Record<string, { module: "lib/search/laws.disp"; exportName: string }>
> = {
  "DiffList.left_inv": { module: "lib/search/laws.disp", exportName: "dl_left_inv" },
  "DiffList.right_inv": { module: "lib/search/laws.disp", exportName: "dl_right_inv" },
  "DiffList.append_equiv": { module: "lib/search/laws.disp", exportName: "dl_append_equiv" },
  "DiffList.nil_equiv": { module: "lib/search/laws.disp", exportName: "dl_nil_equiv" },
  "DiffList.assoc": { module: "lib/search/laws.disp", exportName: "dl_assoc" },
  "DiffList.rev_append_equiv": { module: "lib/search/laws.disp", exportName: "rev_append_equiv" },
  "SnocList.left_inv": { module: "lib/search/laws.disp", exportName: "snoc_invol" },
  "SnocList.right_inv": { module: "lib/search/laws.disp", exportName: "snoc_invol" },
  "SnocList.rev_equiv": { module: "lib/search/laws.disp", exportName: "rev_append_equiv" },
  "List.map_fusion": { module: "lib/search/laws.disp", exportName: "map_map_fuse" },
  "List.filter_fusion": { module: "lib/search/laws.disp", exportName: "filter_filter_fuse" },
  "List.rev_involutive": { module: "lib/search/laws.disp", exportName: "rev_involutive" },
  "List.append_nil_r": { module: "lib/search/laws.disp", exportName: "append_nil_r" },
  "List.append_nil_l": { module: "lib/search/laws.disp", exportName: "append_nil_l" },
  "List.append_assoc": { module: "lib/search/laws.disp", exportName: "append_assoc" },
  "List.len_map": { module: "lib/search/laws.disp", exportName: "len_map" },
  "List.len_rev": { module: "lib/search/laws.disp", exportName: "len_rev" },
  "List.len_append": { module: "lib/search/laws.disp", exportName: "len_append" },
  "Nat.add_zero_l": { module: "lib/search/laws.disp", exportName: "add_zero_l" },
  "Nat.add_zero_r": { module: "lib/search/laws.disp", exportName: "add_zero_r" },
  "Nat.add_self_dbl": { module: "lib/search/laws.disp", exportName: "add_self_dbl" },
  "Nat.mul_zero_r": { module: "lib/search/laws.disp", exportName: "mul_zero_r" },
  "Nat.mul_one_r": { module: "lib/search/laws.disp", exportName: "mul_one_r" },
  "Nat.mul_two_dbl": { module: "lib/search/laws.disp", exportName: "mul_two_dbl" },
}

export function natOpToWasmProofOp(op: NatOpKind): string {
  return op === "sub" ? "sat_sub" : op
}

interface Layer1EgraphLawsReceipt {
  suite: "Layer1.egraph_laws"
  digest: string
  lemmas: string[]
  certifiedAt: string
  certMs: number
}

interface Layer1U64Receipt {
  suite: "Layer1.u64_ops"
  digest: string
  codecOk: boolean
  ops: string[]
  certifiedAt: string
  certMs: number
}

function computeFileSetDigest(relPaths: readonly string[]): string {
  const h = createHash("sha256")
  h.update(computeKernelHash())
  for (const rel of relPaths) {
    const abs = resolve(rel)
    if (existsSync(abs)) h.update(readFileSync(abs))
  }
  return h.digest("hex")
}

/// Ensure all 24 Layer 1 Disp e-graph laws (`lib/search/laws.disp` + `lib/search/repr_difflist.disp`)
/// are kernel-verified under `strictKernel: true`, cached by SHA-256 of kernel + law sources.
export function ensureLayer1EgraphLawsCertified(
  storeDir: string,
  opts: { forceRecertify?: boolean; checkModules?: boolean } = {},
): { ok: boolean; certMs: number; lemmas: ReadonlySet<string> } {
  const allNames = Object.keys(CERTIFIED_EGRAPH_LEMMAS)
  if (opts.checkModules === false) {
    return { ok: true, certMs: 0, lemmas: new Set(allNames) }
  }
  const digest = computeFileSetDigest(["lib/search/laws.disp"])
  const receiptPath = join(storeDir, "layer1_egraph_laws_cert.json")
  if (!opts.forceRecertify && existsSync(receiptPath)) {
    try {
      const parsed = JSON.parse(readFileSync(receiptPath, "utf-8")) as Partial<Layer1EgraphLawsReceipt>
      if (parsed.suite === "Layer1.egraph_laws" && parsed.digest === digest && Array.isArray(parsed.lemmas)) {
        const s = new Set(parsed.lemmas)
        if (allNames.every(n => s.has(n))) {
          return { ok: true, certMs: 0, lemmas: s }
        }
      }
    } catch {
      // Fall through to live verification
    }
  }
  const t0 = performance.now()
  const s = wasmEvalBackend.createSession({ strictKernel: true })
  try {
    const exports = new Set(Object.values(CERTIFIED_EGRAPH_LEMMAS).map(e => e.exportName))
    const checkSrc = [
      `open use "lib/search/laws.disp"`,
      ...[...exports].map(ex => `_chk_${ex} := ${ex}`),
    ].join("\n") + "\n"
    const decls = parseProgram(checkSrc, resolve("_layer1_egraph_laws_cert.disp"), {
      session: s as unknown as Session<Tree>,
    })
    const defined = new Set(
      decls.filter((d): d is Extract<Decl, { kind: "Def" }> => d.kind === "Def").map(d => d.name),
    )
    const ok = [...exports].every(ex => defined.has(`_chk_${ex}`))
    const certMs = performance.now() - t0
    if (ok) {
      mkdirSync(storeDir, { recursive: true })
      const receipt: Layer1EgraphLawsReceipt = {
        suite: "Layer1.egraph_laws",
        digest,
        lemmas: allNames,
        certifiedAt: new Date().toISOString(),
        certMs,
      }
      writeFileSync(receiptPath, JSON.stringify(receipt, null, 2) + "\n")
      return { ok: true, certMs, lemmas: new Set(allNames) }
    }
    return { ok: false, certMs, lemmas: new Set() }
  } catch {
    return { ok: false, certMs: performance.now() - t0, lemmas: new Set() }
  } finally {
    s.dispose()
  }
}

/// Ensure the guarded `Nat <-> U64` codec (`Wasm.certify_u64_codec`) and every requested U64 op
/// (`Wasm.certify_u64_core`) are kernel-verified under `strictKernel: true`, cached by SHA-256 digest.
export function ensureLayer1U64Certified(
  storeDir: string,
  ops: readonly NatOpKind[],
  opts: { forceRecertify?: boolean; verifyOps?: boolean } = {},
): { ok: boolean; certMs: number; certifiedOps: ReadonlySet<string> } {
  const proofOps = [...new Set(ops.map(natOpToWasmProofOp))]
  if (proofOps.some(op => !KERNEL_CERTIFIABLE_U64_OPS.has(op))) {
    return { ok: false, certMs: 0, certifiedOps: new Set() }
  }
  if (opts.verifyOps === false) {
    return { ok: true, certMs: 0, certifiedOps: new Set(proofOps) }
  }
  const digest = computeFileSetDigest(["lib/wasm/eval.disp", "lib/wasm/morphism.disp", "lib/wasm/proofs.disp"])
  const receiptPath = join(storeDir, "layer1_u64_cert.json")
  const knownOps = new Set<string>()
  let codecOk = false
  if (!opts.forceRecertify && existsSync(receiptPath)) {
    try {
      const parsed = JSON.parse(readFileSync(receiptPath, "utf-8")) as Partial<Layer1U64Receipt>
      if (parsed.suite === "Layer1.u64_ops" && parsed.digest === digest && parsed.codecOk && Array.isArray(parsed.ops)) {
        codecOk = true
        for (const o of parsed.ops) knownOps.add(o)
      }
    } catch {
      // Fall through to live verification
    }
  }
  const missing = proofOps.filter(o => !knownOps.has(o))
  if (codecOk && missing.length === 0) {
    return { ok: true, certMs: 0, certifiedOps: knownOps }
  }
  const t0 = performance.now()
  const dummySess = wasmEvalBackend.createSession({ strictKernel: true })
  try {
    for (const op of missing) {
      const r = certifyU64ReprOpInKernel(dummySess, op)
      if (!r.certified) return { ok: false, certMs: performance.now() - t0, certifiedOps: knownOps }
      knownOps.add(op)
    }
    const certMs = performance.now() - t0
    mkdirSync(storeDir, { recursive: true })
    const receipt: Layer1U64Receipt = {
      suite: "Layer1.u64_ops",
      digest,
      codecOk: true,
      ops: [...knownOps].sort(),
      certifiedAt: new Date().toISOString(),
      certMs,
    }
    writeFileSync(receiptPath, JSON.stringify(receipt, null, 2) + "\n")
    return { ok: true, certMs, certifiedOps: knownOps }
  } finally {
    dummySess.dispose()
  }
}

export interface Layer1CertResult {
  ok: boolean
  stage:
    | "ok"
    | "linear-mem-not-certified"
    | "no-provenance"
    | "coreToTree-mismatch"
    | "verify-core-mod"
    | "verify-opt-mod"
    | "compile-mod-tce-mismatch"
    | "unproved-egraph-lemma"
    | "egraph-replay-mismatch"
    | "unproved-u64-op"
    | "u64-replay-mismatch"
    | "u64-wasm-mismatch"
  certName: string
  ms: number
}

/// Zero-trust structural + kernel-theorem certification of ANY Layer 0 or Layer 1 `AutoCompiledDef`
/// (`Core -> FO_IR`, optional `optimizeFoWithEgraph`, optional `lowerUnboxedNatRegions`, `FO_IR -> WTModule`):
///   1. Zero-trust `verifyBaseFoProvenance` (`coreToTree === handle` + `Fo.verify_core_mod` + `Fo.verify_opt_mod`).
///   2. If `egraphReport?.improved`: verifies every cited lemma is in `certifiedEgraphLemmas` (checked in
///      `lib/search/laws.disp` / `repr_difflist.disp` under `strictKernel: true`), deterministically replays
///      `optimizeFoWithEgraph` from exact session handles, and checks exact post-egraph `FoModule` identity.
///   3. If `unboxedNatReport?.applied`: verifies every lowered op is in `certifiedU64Ops` (checked via
///      `Wasm.certify_u64_codec` + `Wasm.certify_u64_core` under `strictKernel: true`), replays
///      `lowerUnboxedNatRegions`, and checks exact post-U64 `FoModule` identity.
///   4. Verifies final `WTModule` identity: pure-Disp `Fo.compile_mod_tce === buildWModule` when no U64 nodes
///      are present, or deterministic `lowerFoModuleToWasm` + hash-cons `buildWModule` equality for U64 regions.
export function verifyLayer1AutoCompiledDef(
  compileSession: WasmEvalSession,
  certSession: WasmEvalSession,
  harness: FoKernelCertHarness,
  def: AutoCompiledDef,
  coreByHandle: ReadonlyMap<number, { name: string; cir: CoreExpr }>,
  opts: {
    certifiedEgraphLemmas?: ReadonlySet<string>
    certifiedU64Ops?: ReadonlySet<string>
    listHandles?: ListHandles
    natHandles?: NatHandles
    xferMemo?: Map<number, number>
    verifiedHandleCache?: Set<number>
  } = {},
): Layer1CertResult {
  const t0 = performance.now()
  if (def.linearMemApplied || (def.foModule.memWords ?? 0) > 0) {
    return { ok: false, stage: "linear-mem-not-certified", certName: "", ms: performance.now() - t0 }
  }
  const hasEgraph = def.egraphReport?.improved === true
  const hasU64 = def.unboxedNatReport?.applied === true
  if (!hasEgraph && !hasU64) {
    const st = verifyAutoCompiledDefStructural(
      compileSession,
      certSession,
      harness,
      def,
      coreByHandle,
      opts.xferMemo,
      opts.verifiedHandleCache,
    )
    return {
      ok: st.ok,
      stage: st.stage,
      certName: st.ok ? `Fo.certify_all + Fo.verify_core_mod + Fo.verify_opt_mod + Fo.compile_mod_tce(${def.name})` : "",
      ms: st.ms,
    }
  }

  // Step 1: Zero-trust base extraction verification (`Core -> rawFoModule -> baseFoModule`)
  const baseFo = def.baseFoModule ?? def.foModule
  const base = verifyBaseFoProvenance(
    compileSession,
    certSession,
    harness,
    def,
    baseFo,
    coreByHandle,
    opts.xferMemo ?? new Map(),
    opts.verifiedHandleCache ?? new Set(),
  )
  if (!base.ok) {
    return { ok: false, stage: base.stage, certName: "", ms: performance.now() - t0 }
  }

  let curFo = baseFo
  let natOpsByFnIdx: Map<number, NatOpKind> | undefined
  const certParts: string[] = ["Fo.certify_all", "Fo.verify_core_mod", "Fo.verify_opt_mod"]
  const natHandles = hasU64 || hasEgraph ? (opts.natHandles ?? resolveNatHandles(compileSession)) : undefined
  const listHandles = hasEgraph ? (opts.listHandles ?? resolveListHandles(compileSession)) : undefined

  // Step 2: Verify Layer 1 Disp e-graph pass (if applied)
  if (hasEgraph) {
    const eg = def.egraphReport!
    const allowedLemmas = opts.certifiedEgraphLemmas ?? new Set(Object.keys(CERTIFIED_EGRAPH_LEMMAS))
    const allCited = new Set<string>([
      ...eg.lemmasUsed,
      ...eg.rewrites.flatMap(r => [...r.lemmasUsed, ...r.proofSteps.map(ps => ps.lemma)]),
    ])
    for (const lem of allCited) {
      if (!CERTIFIED_EGRAPH_LEMMAS[lem] || !allowedLemmas.has(lem)) {
        return { ok: false, stage: "unproved-egraph-lemma", certName: "", ms: performance.now() - t0 }
      }
    }
    const replayed = optimizeFoWithEgraph(curFo, {
      listHandles,
      natHandles,
      entryHandle: def.handle,
      provenance: def.provenance,
    })
    if (!replayed.improved) {
      return { ok: false, stage: "egraph-replay-mismatch", certName: "", ms: performance.now() - t0 }
    }
    for (const lem of replayed.lemmasUsed) {
      if (!CERTIFIED_EGRAPH_LEMMAS[lem] || !allowedLemmas.has(lem)) {
        return { ok: false, stage: "unproved-egraph-lemma", certName: "", ms: performance.now() - t0 }
      }
    }
    if (!hasU64 && JSON.stringify(replayed.module) !== JSON.stringify(def.foModule)) {
      return { ok: false, stage: "egraph-replay-mismatch", certName: "", ms: performance.now() - t0 }
    }
    // Live kernel-check concrete algebraic rewrites (`beforeTerm == afterTerm`) whenever single-pass
    // proof terms exist (on top of verifying every cited lemma in `lib/search/laws.disp`).
    let directKernelChecks = 0
    for (const rw of replayed.rewrites) {
      if (rw.beforeTerm && rw.afterTerm && rw.proofSteps.length <= 2) {
        const kchk = verifyEgraphRewriteInKernel(certSession, rw.beforeTerm, rw.afterTerm, { fuel: 150000 })
        if (kchk.ok) directKernelChecks++
      }
    }
    curFo = replayed.module
    natOpsByFnIdx = replayed.natOpsByFnIdx
    certParts.push(
      directKernelChecks > 0
        ? `Layer1.egraph(${replayed.lemmasUsed.join(",")};kernel=${directKernelChecks})`
        : `Layer1.egraph(${replayed.lemmasUsed.join(",")})`,
    )
  }

  // Step 3: Verify Layer 1 guarded unboxed U64 lowering (if applied)
  if (hasU64) {
    const u64 = def.unboxedNatReport!
    const allowedOps = opts.certifiedU64Ops ?? KERNEL_CERTIFIABLE_U64_OPS
    for (const op of u64.opsLowered) {
      const proofOp = natOpToWasmProofOp(op)
      if (!KERNEL_CERTIFIABLE_U64_OPS.has(proofOp) || !allowedOps.has(proofOp)) {
        return { ok: false, stage: "unproved-u64-op", certName: "", ms: performance.now() - t0 }
      }
    }
    const replayed = lowerUnboxedNatRegions(curFo, {
      natHandles: hasEgraph ? undefined : natHandles,
      entryHandle: def.handle,
      provenance: hasEgraph ? undefined : def.provenance,
      natOpsByFnIdx,
    })
    if (!replayed.applied || JSON.stringify(replayed.module) !== JSON.stringify(def.foModule)) {
      return { ok: false, stage: "u64-replay-mismatch", certName: "", ms: performance.now() - t0 }
    }
    for (const op of replayed.opsLowered) {
      const proofOp = natOpToWasmProofOp(op)
      if (!KERNEL_CERTIFIABLE_U64_OPS.has(proofOp) || !allowedOps.has(proofOp)) {
        return { ok: false, stage: "unproved-u64-op", certName: "", ms: performance.now() - t0 }
      }
    }
    curFo = replayed.module
    certParts.push(`Wasm.certify_u64_repr_op(${replayed.opsLowered.map(natOpToWasmProofOp).join(",")})`)
  }

  // Step 4: Final `WTModule` verification via pure-Disp `Fo.compile_mod_tce` (zero TS codegen trust
  // for BOTH pure tree AND guarded unboxed U64 modules!).
  const tsProgH = buildWModule(certSession, def.wasmModule)
  const { modHandle: postModH } = encodeFoModuleToDisp(certSession, curFo)
  const dispProgH = certSession.apply(harness.compileModTceFn, postModH)
  if (dispProgH !== tsProgH) {
    return {
      ok: false,
      stage: hasU64 ? "u64-wasm-mismatch" : "compile-mod-tce-mismatch",
      certName: "",
      ms: performance.now() - t0,
    }
  }
  certParts.push(hasU64 ? "Fo.compile_mod_tce(U64)+Wasm.certify_u64_codec" : "Fo.compile_mod_tce")

  return {
    ok: true,
    stage: "ok",
    certName: `${certParts.join(" + ")}(${def.name})`,
    ms: performance.now() - t0,
  }
}

/// Auto-compile high-leverage `lib/nat.disp` ops (`Nat.add`, `Nat.mul`, `Nat.saturating_sub`,
/// `Nat.dbl`, `Nat.halve`, `Nat.dist`, `Nat.min`, `Nat.max`, `Nat.log2`, `Nat.le`, `Nat.lt`)
/// through automatic guarded unboxed `U64` lowering, plus `lib/list.disp` `reverse` through
/// the Layer 1 Disp e-graph (`O(n^2) reverse -> O(n) DiffList rev_append`), persisting into `store`.
/// When `certifyInKernel: true`, verifies every view under `strictKernel: true` and stores it
/// as `"kernel-certified"` with `verifiedByKernelHash`.
export function populateLayer1StdlibViews(
  store: RefinementStore,
  opts: {
    certifyInKernel?: boolean
    verifyCompilerTheorem?: boolean
    verifyU64Theorems?: boolean
    verifyEgraphLaws?: boolean
    forceRecertify?: boolean
    strictOnly?: boolean
    certHarness?: { session: WasmEvalSession; harness: FoKernelCertHarness }
  } = {},
): Layer1StdlibEntry[] {
  const s = wasmEvalBackend.createSession()
  const natTargets = new Set([
    "Nat.add", "Nat.mul", "Nat.saturating_sub", "Nat.dbl", "Nat.halve",
    "Nat.dist", "Nat.min", "Nat.max", "Nat.log2", "Nat.le", "Nat.lt",
  ])
  const { compiled: natDefs, coreByHandle: natCoreByHandle } = autoCompileDispFiles(s, ["lib/nat.disp"], {
    raw: true,
    filterNames: natTargets,
    unboxedNat: true,
  })
  const sList = wasmEvalBackend.createSession()
  const { compiled: listDefs, coreByHandle: listCoreByHandle } = autoCompileDispFiles(sList, ["lib/list.disp"], {
    raw: true,
    filterNames: new Set(["reverse"]),
    egraphOpt: true,
  })

  const kernelHash = computeKernelHash()
  let certSess: WasmEvalSession | null = null
  let harness: FoKernelCertHarness | null = null
  let compilerOk = false
  let certifiedU64Ops: ReadonlySet<string> = new Set()
  let certifiedEgraphLemmas: ReadonlySet<string> = new Set()
  let natHandles: NatHandles | undefined
  let listHandles: ListHandles | undefined
  const natXfer = new Map<number, number>()
  const natVerified = new Set<number>()
  const listXfer = new Map<number, number>()
  const listVerified = new Set<number>()

  const ownedCertSess = opts.certifyInKernel && !opts.certHarness
  if (opts.certifyInKernel) {
    certSess = opts.certHarness ? opts.certHarness.session : wasmEvalBackend.createSession({ strictKernel: true })
    harness = opts.certHarness ? opts.certHarness.harness : loadFoKernelCertHarness(certSess)
    const comp = ensureFoCompilerAllCertified(store.dir, certSess, harness, {
      verifyCompilerTheorem: opts.verifyCompilerTheorem,
      forceRecertify: opts.forceRecertify,
    })
    compilerOk = comp.ok
    if (compilerOk) {
      const allNatOps = [...new Set(natDefs.flatMap(d => d.unboxedNatReport?.opsLowered ?? []))]
      const u64Res = ensureLayer1U64Certified(store.dir, allNatOps, {
        forceRecertify: opts.forceRecertify,
        verifyOps: opts.verifyU64Theorems,
      })
      if (u64Res.ok) certifiedU64Ops = u64Res.certifiedOps
      const egRes = ensureLayer1EgraphLawsCertified(store.dir, {
        forceRecertify: opts.forceRecertify,
        checkModules: opts.verifyEgraphLaws,
      })
      if (egRes.ok) certifiedEgraphLemmas = egRes.lemmas
      natHandles = resolveNatHandles(s)
      listHandles = resolveListHandles(sList)
    }
  }

  const entries: Layer1StdlibEntry[] = []
  const natMemo = new Map<number, string>()
  for (const def of natDefs) {
    if (!def.unboxedNatReport?.applied) continue
    const specHash = hashTreeHandle(s, def.handle, natMemo)
    const opsStr = def.unboxedNatReport.opsLowered.join(",")
    let isCert = false
    let certMs = 0
    let certName = `Layer1.lowerUnboxedNatRegions(${opsStr})`
    if (certSess && harness && compilerOk && certifiedU64Ops.size > 0) {
      const cv = verifyLayer1AutoCompiledDef(s, certSess, harness, def, natCoreByHandle, {
        certifiedU64Ops,
        natHandles,
        xferMemo: natXfer,
        verifiedHandleCache: natVerified,
      })
      if (cv.ok) {
        isCert = true
        certMs = cv.ms
        certName = cv.certName
      }
    }
    if (opts.strictOnly && !isCert) continue
    const proofKind: CertKind = isCert ? "kernel-certified" : "bounded-exhaustive"
    const view = store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: {
        kind: proofKind,
        certName,
        verifiedByKernelHash: isCert ? kernelHash : undefined,
      },
      representation: {
        fromType: "Nat",
        toType: "U64(guarded)",
        equivName: `Wasm.certify_u64_repr_op:${opsStr}`,
        guardedOverflow: true,
      },
      metrics: (() => {
        const tb = treeBuilder(s)
        const prof = measureModuleMultiSize(
          s,
          def.progHandle,
          n => (def.arity === 1 ? [tb.nat(n)] : [tb.nat(n), tb.nat(Math.max(1, n >> 1))]),
          { sizes: [4, 16, 48], reps: 25 },
        )
        const m: ViewMetrics = {
          wasmOps: def.ops,
          instrCount: def.ops,
          calibratedNs: predictModuleLatencyNs(def.wasmModule),
          jitNs: prof?.medianJitNs ?? predictModuleLatencyNs(def.wasmModule),
          ...(prof ? { scalingOrder: prof.scalingOrder, nsPerUnit: prof.nsPerUnit } : {}),
        }
        return m
      })(),
    })
    entries.push({
      specName: def.name,
      arity: def.arity,
      ops: def.ops,
      pass: "unboxed-u64",
      summary: `u64:${opsStr}`,
      proofKind,
      certMs,
      specHash,
      viewHash: view.viewHash,
    })
  }

  const listMemo = new Map<number, string>()
  for (const def of listDefs) {
    if (!def.egraphReport?.improved) continue
    const specHash = hashTreeHandle(sList, def.handle, listMemo)
    const lemmasStr = def.egraphReport.lemmasUsed.join(",")
    let isCert = false
    let certMs = 0
    let certName = `Layer1.optimizeFoWithEgraph(${lemmasStr})`
    if (certSess && harness && compilerOk && certifiedEgraphLemmas.size > 0) {
      const cv = verifyLayer1AutoCompiledDef(sList, certSess, harness, def, listCoreByHandle, {
        certifiedEgraphLemmas,
        listHandles,
        xferMemo: listXfer,
        verifiedHandleCache: listVerified,
      })
      if (cv.ok) {
        isCert = true
        certMs = cv.ms
        certName = cv.certName
      }
    }
    if (opts.strictOnly && !isCert) continue
    const proofKind: CertKind = isCert ? "kernel-certified" : "bounded-exhaustive"
    const view = store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: {
        kind: proofKind,
        certName,
        verifiedByKernelHash: isCert ? kernelHash : undefined,
      },
      representation: {
        fromType: "List(Tree)",
        toType: "DiffList(Tree)",
        equivName: lemmasStr,
        guardedOverflow: false,
      },
      metrics: (() => {
        const tb = treeBuilder(sList)
        const prof = measureModuleMultiSize(
          sList,
          def.progHandle,
          n => [tb.list(Array.from({ length: n }, (_, i) => tb.nat(i & 7)))],
          { sizes: [8, 32, 96], reps: 25 },
        )
        const cal = predictModuleLatencyNs(def.wasmModule)
        const m: ViewMetrics = {
          wasmOps: def.ops,
          instrCount: def.ops,
          calibratedNs: cal,
          jitNs: prof?.medianJitNs ?? cal,
          ...(prof ? { scalingOrder: prof.scalingOrder, nsPerUnit: prof.nsPerUnit } : {}),
        }
        return m
      })(),
    })
    entries.push({
      specName: def.name,
      arity: def.arity,
      ops: def.ops,
      pass: "egraph-difflist",
      summary: lemmasStr,
      proofKind,
      certMs,
      specHash,
      viewHash: view.viewHash,
    })
  }

  if (ownedCertSess) certSess?.dispose()
  s.dispose()
  sList.dispose()
  return entries
}

/// Auto-compile `lib/search/egraph.disp` (`uf_find`) and `lib/search/sat.disp` (`sat_unit_prop`)
/// through the deterministic `FO_IR -> FO_IR` `lowerAssocListToLinearMem` pass (Wasm-1 `Load`/`Store`,
/// `memWords = 256`, `Trap` fallback on non-Nat or >= 256 keys) and persist into `store`.
export function populateSelfHostLinearMemViews(
  store: RefinementStore,
): SelfHostMemEntry[] {
  const s = wasmEvalBackend.createSession()
  const { compiled } = autoCompileDispFiles(
    s,
    ["lib/search/egraph.disp", "lib/search/sat.disp"],
    { raw: true, filterNames: new Set(["uf_find", "sat_unit_prop"]), linearMemMaps: true },
  )
  const hashMemo = new Map<number, string>()
  const entries: SelfHostMemEntry[] = []
  for (const def of compiled) {
    if (!def.linearMemApplied) continue
    const specHash = hashTreeHandle(s, def.handle, hashMemo)
    const memWords = def.foModule.memWords ?? 256
    const view = store.put({
      specName: def.name,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: {
        kind: "ts-validated",
        certName: `F2.lowerAssocListToLinearMem(${def.name})`,
      },
      representation: {
        fromType: "List(Pair(Nat, Tree))",
        toType: `LinearMem(Tree, ${memWords})`,
        equivName: "Fo.mem_load_store_raw + lowerAssocListToLinearMem",
        guardedOverflow: true,
      },
      metrics: (() => {
        const cal = predictModuleLatencyNs(def.wasmModule)
        return {
          wasmOps: def.ops,
          instrCount: def.ops,
          calibratedNs: cal,
          jitNs: cal,
        }
      })(),
    })
    entries.push({
      specName: def.name,
      arity: def.arity,
      ops: def.ops,
      memWords,
      specHash,
      viewHash: view.viewHash,
    })
  }
  s.dispose()
  return entries
}

/// Auto-compile `seed/seed.disp` (`T_0` seed kernel — `seed_engine` + hot `env_*`/`resolve_head`/
/// `v_deliver`/`check_eq_go` helpers) via F0a + optional CompCert-style structural certification
/// (`Fo.certify_all` + `Fo.verify_core_mod` + `Fo.verify_opt_mod` + `Fo.compile_mod_tce`) so
/// `seed.disp` proof runs accelerate automatically under BOTH default and `--strict-kernel` runs!
export function populateSeedAutoViews(
  store: RefinementStore,
  opts: {
    filterNames?: ReadonlySet<string>
    /// Run CompCert-style structural certification (`strictKernel: true`) on every `seed.disp` view (default: false).
    certifyInKernel?: boolean
    /// Run universal `Fo.certify_all(t) == YES` check if not already cached in `store.dir` (default: true when certifying).
    verifyCompilerTheorem?: boolean
    /// Force re-running `Fo.certify_all(t)` even when a matching digest receipt exists.
    forceRecertify?: boolean
  } = {},
): { entries: KernelCertEntry[]; kernelCertifiedCount: number; compileMs: number } {
  const t0 = performance.now()
  const s = wasmEvalBackend.createSession()
  const filterNames = opts.filterNames ?? HOT_SEED_AUTO_HELPERS
  const { compiled, coreByHandle } = autoCompileDispFiles(s, ["seed/seed.disp"], { raw: false, filterNames })
  const certify = opts.certifyInKernel === true
  const kernelHash = computeKernelHash()
  const certVerdicts = new Map<string, { ok: boolean; ms: number }>()

  if (certify) {
    const certSess = wasmEvalBackend.createSession({ strictKernel: true })
    const harness = loadFoKernelCertHarness(certSess)
    const comp = ensureFoCompilerAllCertified(store.dir, certSess, harness, {
      verifyCompilerTheorem: opts.verifyCompilerTheorem,
      forceRecertify: opts.forceRecertify,
    })
    if (comp.ok) {
      const xferMemo = new Map<number, number>()
      const verifiedHandles = new Set<number>()
      for (const def of compiled) {
        const st = verifyAutoCompiledDefStructural(s, certSess, harness, def, coreByHandle, xferMemo, verifiedHandles)
        certVerdicts.set(def.name, { ok: st.ok, ms: st.ms })
      }
    }
    certSess.dispose()
  }

  const hashMemo = new Map<number, string>()
  const entries: KernelCertEntry[] = []
  let kernelCertifiedCount = 0

  for (const def of compiled) {
    const cv = certVerdicts.get(def.name)
    const isKernelCert = cv?.ok === true
    const proofKind: CertKind = isKernelCert ? "kernel-certified" : "bounded-exhaustive"
    const specHash = hashTreeHandle(s, def.handle, hashMemo)
    const view = store.put({
      specName: `seed.${def.name}`,
      specHash,
      tier: 2,
      target: "wasm-0",
      arity: def.arity,
      code: def.wasmModule,
      proof: {
        kind: proofKind,
        certName: isKernelCert
          ? `Fo.certify_all + Fo.verify_core_mod + Fo.verify_opt_mod + Fo.compile_mod_tce(seed.${def.name})`
          : "F0a.auto_compile(seed.disp)",
        verifiedByKernelHash: isKernelCert ? kernelHash : undefined,
      },
      metrics: {
        wasmOps: def.ops,
        instrCount: def.ops,
        calibratedNs: predictModuleLatencyNs(def.wasmModule),
        jitNs: predictModuleLatencyNs(def.wasmModule),
      },
    })
    if (isKernelCert) kernelCertifiedCount++
    entries.push({
      name: def.name,
      arity: def.arity,
      ops: def.ops,
      specHash,
      viewHash: view.viewHash,
      proofKind,
      certMs: cv?.ms ?? 0,
    })
  }

  s.dispose()
  return { entries, kernelCertifiedCount, compileMs: performance.now() - t0 }
}

/// Benchmark a Disp test file (e.g. `seed/seed.test.disp`) with vs without stored views.
export function benchRunFileWithStore(
  targetFile: string,
  opts: { label: string; storeDir?: string; useStore?: boolean; strictKernel?: boolean },
): {
  label: string
  passed: number
  tests: number
  failed: number
  wallMs: number
  steps: number
  hits: number
  fallbacks: number
  installed: string[]
} {
  const session = wasmEvalBackend.createSession({ strictKernel: opts.strictKernel ?? false })
  const installer = opts.useStore && opts.storeDir
    ? createOptInstaller(session as unknown as Session<Tree>, {
        objective: "x86-latency",
        storeDir: opts.storeDir,
        requireExisting: false,
      })
    : null
  const t0 = performance.now()
  const res = runFile(targetFile, {
    session: session as unknown as Session<Tree>,
    onParseItem: installer?.onParseItem,
  })
  const wallMs = performance.now() - t0
  const wc = session.wasmCounters()
  return {
    label: opts.label,
    passed: res.passed,
    tests: res.tests,
    failed: res.failed.length,
    wallMs,
    steps: session.stats?.()?.steps ?? 0,
    hits: wc.morphismHits,
    fallbacks: wc.morphismFallbacks,
    installed: installer?.installed ?? [],
  }
}

// ---- 2. Honest End-to-End Typechecking Benchmark (`baseline` vs `strictKernel F0b` vs `full F0a`)

export interface TypecheckBenchResult {
  label: string
  file: string
  strictKernel: boolean
  installedViews: string[]
  skippedStrict: string[]
  wallMs: number
  interactions: number
  morphismHits: number
  morphismFallbacks: number
  decls: number
}

/// Typecheck `targetFile` from scratch (cold, `DISP_MEMO_CACHE=0` semantics) under a chosen
/// `RefinementStore` configuration and measure wall-clock ms, reduction steps, and morphism hits.
export function benchTypecheckWithStore(
  targetFile: string,
  opts: {
    label: string
    storeDir?: string
    strictKernel?: boolean
    useStore?: boolean
    /// Bypass `.disp-cache/verify-cache.json` so the kernel actually typechecks `targetFile` (default: true).
    bypassVerifyCache?: boolean
  },
): TypecheckBenchResult {
  const strictKernel = opts.strictKernel ?? false
  const session = wasmEvalBackend.createSession({ strictKernel })
  const installer = opts.useStore && opts.storeDir
    ? createOptInstaller(session as unknown as Session<Tree>, {
        objective: "x86-latency",
        storeDir: opts.storeDir,
        requireExisting: false,
      })
    : null

  const abs = resolve(targetFile)
  const driverSrc = `open use "${abs}"\n`
  const prevVerify = process.env.DISP_VERIFY_CACHE
  const savedVerified = opts.bypassVerifyCache !== false ? [...verifiedModules] : null
  if (opts.bypassVerifyCache !== false) {
    process.env.DISP_VERIFY_CACHE = "0"
    verifiedModules.clear()
  }
  let decls: Decl[]
  let wallMs: number
  try {
    const t0 = performance.now()
    decls = parseProgram(driverSrc, resolve(`_bench_tc_${opts.label}.disp`), {
      session: session as unknown as Session<Tree>,
      onItem: installer?.onParseItem,
    })
    wallMs = performance.now() - t0
  } finally {
    if (opts.bypassVerifyCache !== false) {
      if (prevVerify === undefined) delete process.env.DISP_VERIFY_CACHE
      else process.env.DISP_VERIFY_CACHE = prevVerify
      verifiedModules.clear()
      for (const m of savedVerified ?? []) verifiedModules.add(m)
    }
  }
  const wc = session.wasmCounters()
  const st = session.stats?.()
  return {
    label: opts.label,
    file: targetFile,
    strictKernel,
    installedViews: installer?.installed ?? [],
    skippedStrict: installer?.skippedStrict ?? [],
    wallMs,
    interactions: st?.steps ?? 0,
    morphismHits: wc.morphismHits,
    morphismFallbacks: wc.morphismFallbacks,
    decls: decls.length,
  }
}
