// Layer 4 CLI: Whole-`lib/` optimizer driver + live Claude (`fable` -> `opus`) pass +
// honest 3-way ablation (`egg`-only vs `claude`-only vs `egg+claude`) scored by tropical MetaLoss.
//
//   tsx evaluators/wasm-eval/flywheel/optimize-lib.ts                  cached / offline run
//   tsx evaluators/wasm-eval/flywheel/optimize-lib.ts --live           live claude (fable -> opus)
//   tsx evaluators/wasm-eval/flywheel/optimize-lib.ts --ablate         3-way ablation + MetaLoss
//   tsx evaluators/wasm-eval/flywheel/optimize-lib.ts --limit 8        cap target count

import { dirname, join } from "node:path"
import { fileURLToPath } from "node:url"
import { wasmEvalAvailable, wasmEvalArtifactPath, wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { recordWinnerToStore } from "./apply.js"
import { formatWFunc, instrCount } from "./ast.js"
import {
  Archive,
  STRATEGIES,
  emptyKnowledge,
  loadKnowledge,
  saveKnowledge,
  type KnowledgeState,
  type Strategy,
} from "./archive.js"
import { DEFAULT_LIB_MODULES, buildLibProblemView, discoverAndProfileCorpus, type CorpusDiscovery, type DiscoveredDef } from "./corpus.js"
import { freeSession } from "./bench-lib.js"
import { loadLibrary, type Library } from "./library.js"
import { ClaudeCliBackend, RecordingLlmBackend, type LlmBackend } from "./llm-proposer.js"
import { computeMetaLoss, type MetaLossReport, type MetaProblemOutcome } from "./score.js"
import { RefinementStore } from "../../../src/opt/store.js"
import { buildStrategyWorkers, runCascade, type WorkerContext, type WorkerOutcome } from "./workers.js"
import { RepSwapWorker, certifyU64ReprOpInKernel, findRepresentation, recordReprWasmView } from "./representations.js"

const HERE = dirname(fileURLToPath(import.meta.url))
export const RULES_PATH = join(HERE, "rules.json")
export const LLM_CACHE_PATH = join(HERE, "llm-cache.json")
export const LIBRARY_PATH = join(HERE, "library.json")

export interface TargetRunSummary {
  name: string
  file: string
  arity: number
  selfSteps: number
  baselineNs: number
  winnerNs: number | null
  speedup: number | null
  solvedBy: string
  winnerCode: string
  opsBeforePolish: number | null
  opsAfterPolish: number | null
  polishRules: string[]
  tokens: number
  spendMs: number
  distilledRules: number
  rejectedRules: number
  morphismRegistered: boolean
  wasmBytes: number | null
  storedViewHash: string | null
}

export interface CorpusRunReport {
  strategy: string
  discovered: number
  eligible: number
  deferredHigherOrder: number
  targets: TargetRunSummary[]
  metaLoss: MetaLossReport
  totalDistilledRules: number
  totalRejectedRules: number
}

export async function runCorpusStrategy(
  strategy: Strategy,
  opts: {
    moduleFiles?: readonly string[]
    targetNames?: readonly string[]
    limit?: number
    llm?: LlmBackend
    state?: KnowledgeState
    library?: Library | null
    registerLive?: boolean
    fuzzRuleInputs?: number
    certifyDistilledRules?: boolean
    certifyReprViews?: boolean
    store?: RefinementStore | null
    session?: WasmEvalSession
    corpus?: CorpusDiscovery
  } = {},
): Promise<CorpusRunReport> {
  const ownsSession = !opts.session
  const session = opts.session ?? wasmEvalBackend.createSession()
  try {
    const corpus = opts.corpus ?? discoverAndProfileCorpus(session, opts.moduleFiles ?? DEFAULT_LIB_MODULES)
    let selected: DiscoveredDef[] = corpus.eligible.filter(d => d.arity >= 1 && d.arity <= 3)
    if (opts.targetNames && opts.targetNames.length > 0) {
      const want = new Set(opts.targetNames)
      selected = selected.filter(d => want.has(d.name))
    }
    if (opts.limit && selected.length > opts.limit) selected = selected.slice(0, opts.limit)

    const state = opts.state ?? emptyKnowledge()
    const targets: TargetRunSummary[] = []
    const metaOutcomes: MetaProblemOutcome[] = []
    let totalDistilledRules = 0
    let totalRejectedRules = 0

    for (const def of selected) {
      const archive = new Archive(def.name)
      const problem = buildLibProblemView(session, def, archive)
      // Re-create archive with measured baseline score
      const runArchive = new Archive(def.name, problem.baselineScore)
      const ctx: WorkerContext = {
        session,
        problem,
        archive: runArchive,
        state,
        strategy,
        library: opts.library ?? undefined,
        fuzzRuleInputs: opts.fuzzRuleInputs ?? 1000,
        certifyDistilledRules: opts.certifyDistilledRules ?? false,
      }
      const workers = [
        ...(strategy.useRepSwap ? [new RepSwapWorker()] : []),
        ...buildStrategyWorkers(strategy, opts.llm),
      ]
      const wOuts: WorkerOutcome[] = await runCascade(ctx, workers)
      const spendMs = wOuts.reduce((sum, o) => sum + o.ms, 0)

      const inc = runArchive.incumbent
      const bestAttempt = inc
        ? runArchive.history.find(h => h.worker === inc.worker && h.round === inc.round && h.result.rich.ok)
        : undefined
      const distilled = wOuts.reduce((n, o) => n + o.distilledRules, 0)
      const rejected = wOuts.reduce((n, o) => n + o.rejectedRules, 0)
      totalDistilledRules += distilled
      totalRejectedRules += rejected

      let morphismRegistered = false
      let wasmBytes: number | null = null
      let storedViewHash: string | null = null
      if (inc) {
        const emitted = session.wasmEmitBytes(inc.progHandle)
        if (emitted) wasmBytes = emitted.length
        if (opts.registerLive !== false) {
          morphismRegistered = session.registerWasmMorphism(def.handle, inc.progHandle, def.arity)
        }
        if (opts.store) {
          const metrics = {
            jitNs: inc.score,
            wasmOps: bestAttempt?.result.rich.ok ? bestAttempt.result.rich.ops : undefined,
            instrCount: instrCount(inc.fn),
            ...(wasmBytes !== null ? { wasmBytes } : {}),
          }
          const rulesUsed = bestAttempt ? bestAttempt.polishRules : []
          let proof: import("../../../src/opt/store.js").ProofReceipt = {
            kind: "bounded-exhaustive" as const,
            rulesUsed,
          }
          if (inc.worker === "rep-swap" && opts.certifyReprViews && inc.label) {
            const cert = certifyU64ReprOpInKernel(session, inc.label)
            if (cert.certified) {
              proof = {
                kind: "kernel-certified",
                certName: cert.certName,
                verifiedByKernelHash: opts.store.kernelHash,
                rulesUsed,
              }
            }
          }
          const sv = inc.worker === "rep-swap"
            ? recordReprWasmView(opts.store, session, {
                specName: def.name,
                specHandle: def.handle,
                code: inc.fn,
                arity: def.arity,
                repr: findRepresentation("nat-u64-guarded")!,
                proof,
                metrics,
                cacheWasmBytes: true,
              })
            : recordWinnerToStore(opts.store, session, {
                specName: def.name,
                specHandle: def.handle,
                code: inc.fn,
                arity: def.arity,
                proof,
                metrics,
                cacheWasmBytes: true,
              })
          storedViewHash = sv.viewHash
        }
      }

      const baseNs = problem.baselineScore ?? 0
      const winNs = inc ? inc.score : null
      targets.push({
        name: def.name,
        file: def.file,
        arity: def.arity,
        selfSteps: def.selfSteps,
        baselineNs: baseNs,
        winnerNs: winNs,
        speedup: winNs !== null && baseNs > 0 ? baseNs / winNs : null,
        solvedBy: inc ? inc.worker : "baseline",
        winnerCode: inc ? formatWFunc(inc.fn) : "—",
        opsBeforePolish: bestAttempt ? bestAttempt.opsBeforePolish : null,
        opsAfterPolish: inc ? instrCount(inc.fn) : null,
        polishRules: bestAttempt ? bestAttempt.polishRules : [],
        tokens: runArchive.totalTokens,
        spendMs,
        distilledRules: distilled,
        rejectedRules: rejected,
        morphismRegistered,
        wasmBytes,
        storedViewHash,
      })

      // In tropical MetaLoss, falling back to baseline stays finite (no soundness violation);
      // convert ns -> ms for commensurate units with spendMs.
      metaOutcomes.push({
        target: def.name,
        weight: problem.weight,
        spendMs,
        baselineScore: baseNs / 1e6,
        finalScore: (winNs ?? baseNs) / 1e6,
        solvedBy: inc ? inc.worker : "baseline",
      })
    }

    return {
      strategy: strategy.name,
      discovered: corpus.defs.length,
      eligible: corpus.eligible.length,
      deferredHigherOrder: corpus.deferredHigherOrder.length,
      targets,
      metaLoss: computeMetaLoss(metaOutcomes),
      totalDistilledRules,
      totalRejectedRules,
    }
  } finally {
    if (ownsSession) await freeSession(session)
  }
}

function fmtReport(r: CorpusRunReport): string {
  const lines: string[] = []
  lines.push(`## Strategy: ${r.strategy} (discovered ${r.discovered}, eligible ${r.eligible}, deferred higher-order ${r.deferredHigherOrder})`)
  lines.push(`| target | self steps | solved by | baseline µs | winner µs | speedup | ops (before→after egg) | tokens | spend ms |`)
  lines.push(`|---|---|---|---|---|---|---|---|---|`)
  for (const t of r.targets) {
    const ops = t.opsAfterPolish !== null ? `${t.opsBeforePolish ?? t.opsAfterPolish}→${t.opsAfterPolish}` : "—"
    lines.push(
      `| ${t.name} | ${t.selfSteps} | ${t.solvedBy} | ${(t.baselineNs / 1e3).toFixed(1)} | ${t.winnerNs !== null ? (t.winnerNs / 1e3).toFixed(2) : "—"} | ${t.speedup !== null ? t.speedup.toFixed(1) + "×" : "—"} | ${ops} | ${t.tokens} | ${t.spendMs.toFixed(0)} |`,
    )
  }
  const m = r.metaLoss
  lines.push(
    `\nMetaLoss: ${m.totalMetaLoss?.toFixed(1) ?? "∞"} ms (baseline ${m.baselineTotal?.toFixed(1) ?? "∞"} ms, improved ${m.improved}/${m.outcomes.length}, unsound ${m.unsound}, spend ${m.totalSpendMs.toFixed(0)} ms, rules distilled ${r.totalDistilledRules}, rejected ${r.totalRejectedRules})`,
  )
  return lines.join("\n")
}

// Curated diverse first-order `lib/` slice spanning easy + hard (multi-loop / structural) targets
export const DEFAULT_LIVE_TARGETS = [
  "Nat.add",
  "Nat.saturating_sub",
  "Nat.mul",
  "Nat.le",
  "Nat.min",
  "List.len",
  "List.rev",
  "List.append",
  "List.take",
  "List.skip",
  "List.last",
  "Option.unwrap_or",
]

// Additional first-order + higher-order (`TApply`) `lib/` targets unlocked in Step 3
export const EXTRA_FIRST_ORDER_TARGETS = [
  "Nat.max",
  "Nat.lt",
  "Nat.dist",
  "List.is_empty",
  "List.get",
  "Option.is_some",
  "Result.is_ok",
  "Result.unwrap_or",
]

export const HIGHER_ORDER_TARGETS = [
  "List.map",
  "List.filter",
  "List.fold",
  "List.any",
  "List.all",
  "List.find",
  "Option.map",
  "Result.map",
]

export const EXPANDED_LIB_TARGETS = [
  ...DEFAULT_LIVE_TARGETS,
  ...EXTRA_FIRST_ORDER_TARGETS,
  ...HIGHER_ORDER_TARGETS,
]

if (process.argv[1] && import.meta.url.endsWith(process.argv[1].split("/").pop()!)) {
  if (!wasmEvalAvailable()) {
    console.error(`wasm-eval artifact missing: ${wasmEvalArtifactPath()}`)
    process.exit(1)
  }
  const live = process.argv.includes("--live")
  const ablate = process.argv.includes("--ablate")
  const expanded = process.argv.includes("--expanded")
  const hoOnly = process.argv.includes("--higher-order")
  const extraFoOnly = process.argv.includes("--extra-fo")
  const certify = process.argv.includes("--certify")
  const limIdx = process.argv.indexOf("--limit")
  const pool = hoOnly
    ? HIGHER_ORDER_TARGETS
    : extraFoOnly
      ? EXTRA_FIRST_ORDER_TARGETS
      : expanded
        ? EXPANDED_LIB_TARGETS
        : DEFAULT_LIVE_TARGETS
  const limit = limIdx >= 0 ? Number(process.argv[limIdx + 1]) : pool.length
  const targetNames = pool.slice(0, limit)
  const noStore = process.argv.includes("--no-store")
  const storeArg = process.argv.find(a => a.startsWith("--store="))
  const store = noStore ? null : new RefinementStore(storeArg ? storeArg.slice("--store=".length) : undefined)
  const lib = loadLibrary(LIBRARY_PATH)
  const state = loadKnowledge(RULES_PATH)
  const llm = live ? new RecordingLlmBackend(new ClaudeCliBackend(), LLM_CACHE_PATH) : undefined

  if (ablate) {
    const stratList = [STRATEGIES.egraphOnly, STRATEGIES.claudeOnly, STRATEGIES.combined]
    for (const s of stratList) {
      const r = await runCorpusStrategy(s, {
        targetNames,
        llm: live ? llm : new RecordingLlmBackend(new ClaudeCliBackend(), LLM_CACHE_PATH),
        state: JSON.parse(JSON.stringify(state)) as KnowledgeState,
        library: lib,
        certifyDistilledRules: certify,
        store,
      })
      console.log(fmtReport(r))
      console.log("")
    }
  } else {
    const r = await runCorpusStrategy(STRATEGIES.combined, {
      targetNames,
      llm,
      state,
      library: lib,
      certifyDistilledRules: certify,
      store,
    })
    saveKnowledge(RULES_PATH, state)
    console.log(fmtReport(r))
  }
}
