// Step 4: Disp-Native `meta_score` Self-Play / Meta-Optimization Loop over Searchers.
//
// Puts disp's own `Score.total` (`lib/search/scorer.disp`) in charge of ranking candidate
// searcher configurations `(Strategy + EgraphWeightConfig)`. The searchers run outside disp, so
// their spend and winner scores are reported in, with the spend as one more weight-1 part:
//   meta_score(spend, [(w_1, score_1), ...]) = Score.total([(1, Some(spend)), (w_1, score_1), ...])
//   = Some(spend + sum(w_i * score_i)), or None (+∞) if ANY target outcome is unsound.
//
//   tsx evaluators/wasm-eval/flywheel/meta-opt.ts

import { dirname, join, resolve } from "node:path"
import { fileURLToPath } from "node:url"
import { parseProgram } from "../../../src/compile.js"
import { wasmEvalAvailable, wasmEvalArtifactPath, wasmEvalBackend, type WasmEvalSession } from "../../../src/eval/wasm-eval.js"
import { treeBuilder } from "./ast.js"
import {
  STRATEGIES,
  loadKnowledge,
  type EgraphWeightConfig,
  type KnowledgeState,
  type Strategy,
} from "./archive.js"
import { freeSession } from "./bench-lib.js"
import { DEFAULT_LIB_MODULES, discoverAndProfileCorpus } from "./corpus.js"
import { encodeDispScore, readDispScore } from "./disp-loss.js"
import { loadLibrary, type Library } from "./library.js"
import { ClaudeCliBackend, RecordingLlmBackend, type LlmBackend } from "./llm-proposer.js"
import {
  DEFAULT_LIVE_TARGETS,
  LIBRARY_PATH,
  LLM_CACHE_PATH,
  RULES_PATH,
  runCorpusStrategy,
  type CorpusRunReport,
} from "./optimize-lib.js"
import type { Score } from "./score.js"

const HERE = dirname(fileURLToPath(import.meta.url))
const REPO = join(HERE, "..", "..", "..")

// ---- Disp-native `meta_score` handle & evaluator

export interface DispMetaOutcome {
  weight: number
  /// Score in integer Nat units (`null` = `+∞`, unsound -> absorbs entire `meta_score` to `None`)
  score: Score
}

export interface DispMetaScorer {
  session: WasmEvalSession
  metaScoreHandle: number
  eval(spendUnits: number, outcomes: readonly DispMetaOutcome[]): Score
  dispose(): Promise<void>
}

/// Load `lib/search/scorer.disp` and expose `meta_score(spend, outcomes)` over its `Score.total : List(Pair(Nat, Score)) -> Score`.
export function createDispMetaScorer(): DispMetaScorer {
  const session = wasmEvalBackend.createSession()
  const scorerPath = resolve(REPO, "lib/search/scorer.disp")
  const decls = parseProgram(`open use "${scorerPath}"\n_meta := Score.total\n`, resolve(REPO, "lib/search/_meta_driver.disp"), {
    session: session as never,
  }) as unknown as { kind: string; name: string; tree: number }[]
  const metaDef = decls.find(d => d.kind === "Def" && d.name === "_meta")
  if (!metaDef) throw new Error("failed to load Score.total from lib/search/scorer.disp")
  const metaScoreHandle = metaDef.tree

  return {
    session,
    metaScoreHandle,
    eval(spendUnits: number, outcomes: readonly DispMetaOutcome[]): Score {
      const b = treeBuilder(session)
      // Cap Nat size cleanly (Peano Nats): keep units in compact scale (e.g. 0..50_000)
      // The search spend is one more weight-1 part of the total
      const spendPart = b.pair(b.nat(1), encodeDispScore(session, Math.max(0, Math.round(spendUnits))))
      const items = outcomes.map(o => b.pair(b.nat(Math.max(1, Math.round(o.weight))), encodeDispScore(session, o.score)))
      return readDispScore(session, session.apply(metaScoreHandle, b.list([spendPart, ...items])))
    },
    async dispose() {
      await freeSession(session)
    },
  }
}

/// Convert a `CorpusRunReport` into compact integer Nat units for disp's Peano `meta_score`:
/// - `spendUnits`: wall ms / 10 + tokens / 200 (reflects both compute + LLM token cost)
/// - per-target `weight`: scaled 1..5 by profiler hotness
/// - per-target `score`: winner µs (rounded integer, min 1); `null` if unsound (absorbs to +∞)
export function reportToDispMetaInputs(
  r: CorpusRunReport,
  opts: { poisonUnsound?: boolean } = {},
): { spendUnits: number; outcomes: DispMetaOutcome[]; totalTokens: number } {
  const totalTokens = r.targets.reduce((n, t) => n + t.tokens, 0)
  // Scale to compact Peano Nat units (~0..5000): 1 unit ≈ 100ms search spend or 200 LLM tokens
  const spendUnits = Math.round(r.metaLoss.totalSpendMs / 100 + totalTokens / 200)
  const outcomes: DispMetaOutcome[] = r.targets.map((t, idx) => {
    const rawWeight = r.metaLoss.outcomes[idx]?.weight ?? 100
    const weight = Math.max(1, Math.min(5, Math.round(rawWeight / 200) || 1))
    if (opts.poisonUnsound && idx === 0) return { weight, score: null }
    const ns = t.winnerNs ?? t.baselineNs
    // Winner latency in compact µs units (baseline falls back to full disp latency, heavily penalized!)
    const us = Math.max(1, Math.round(ns / 1000))
    return { weight, score: us }
  })
  return { spendUnits, outcomes, totalTokens }
}

// ---- Strategy space & coordinate-descent / beam mutations

export interface MetaCandidateEval {
  round: number
  strategy: Strategy
  dispMetaScore: Score
  spendUnits: number
  totalTokens: number
  spendMs: number
  improved: number
  totalTargets: number
  meanSpeedup: number
  acceptedAsIncumbent: boolean
  note: string
}

export interface MetaOptReport {
  targets: string[]
  rounds: number
  initial: MetaCandidateEval
  best: MetaCandidateEval
  poisonedControlScore: Score
  history: MetaCandidateEval[]
}

export const WEIGHT_PROFILES: Record<string, EgraphWeightConfig> = {
  default: { opWeight: 1, mulWeight: 2, divWeight: 5, ifWeight: 2, treeAllocWeight: 2, treeEqWeight: 3 },
  allocHeavy: { opWeight: 1, mulWeight: 2, divWeight: 5, ifWeight: 2, treeAllocWeight: 6, treeEqWeight: 3 },
  branchHeavy: { opWeight: 1, mulWeight: 2, divWeight: 5, ifWeight: 6, treeAllocWeight: 2, treeEqWeight: 3 },
  compact: { opWeight: 1, mulWeight: 1, divWeight: 2, ifWeight: 1, treeAllocWeight: 1, treeEqWeight: 1 },
}

/// Generate concrete neighboring Strategy mutations around an incumbent Strategy.
export function mutateStrategy(base: Strategy, round: number): { strategy: Strategy; note: string }[] {
  const out: { strategy: Strategy; note: string }[] = []
  const mk = (patch: Partial<Strategy>, suffix: string, note: string) =>
    out.push({ strategy: { ...base, ...patch, name: `${base.name}+${suffix}` }, note })

  if (round === 1) {
    // Round 1: explore Tier-1 budget, rule certification filter, polish toggle, and targetSpeedup
    mk({ enumMaxProposals: 400 }, "enum400", "shrink Tier-1 enum budget 2500 -> 400")
    mk({ enumMaxProposals: 1200 }, "enum1200", "halve Tier-1 enum budget 2500 -> 1200")
    mk({ certifiedRulesOnly: !base.certifiedRulesOnly }, base.certifiedRulesOnly ? "allRules" : "certOnly", "toggle certifiedRulesOnly")
    mk({ polishWithEgraph: !base.polishWithEgraph }, base.polishWithEgraph ? "noPolish" : "polish", "toggle egg post-polish")
    mk({ useEnumLibrary: !base.useEnumLibrary }, base.useEnumLibrary ? "noEnum" : "withEnum", "toggle Tier-1 enum+lib")
  } else {
    // Round 2+: explore egg cost weights, iteration limits, and escalation threshold
    mk({ egraphWeights: WEIGHT_PROFILES.allocHeavy }, "wAlloc", "egg weight profile: alloc-heavy")
    mk({ egraphWeights: WEIGHT_PROFILES.compact }, "wCompact", "egg weight profile: compact")
    mk({ egraphIterLimit: 10, egraphNodeLimit: 2000 }, "iter10", "tighter egg limits (10 iters / 2k nodes)")
    mk({ targetSpeedup: 1.2 }, "spd1.2", "lower escalation threshold targetSpeedup=1.2")
    mk({ targetSpeedup: 5.0 }, "spd5.0", "higher escalation threshold targetSpeedup=5.0")
  }
  return out
}

function strategyKey(s: Strategy): string {
  return JSON.stringify({
    useEnumLibrary: s.useEnumLibrary,
    enumMaxProposals: s.enumMaxProposals ?? 2500,
    useEgraph: s.useEgraph,
    useFable: s.useFable,
    useOpus: s.useOpus,
    polishWithEgraph: s.polishWithEgraph,
    certifiedRulesOnly: s.certifiedRulesOnly,
    fableRounds: s.fableRounds,
    opusRounds: s.opusRounds,
    egraphIterLimit: s.egraphIterLimit,
    egraphNodeLimit: s.egraphNodeLimit,
    egraphWeights: s.egraphWeights ?? WEIGHT_PROFILES.default,
    targetSpeedup: s.targetSpeedup,
  })
}

/// Run the disp-native `meta_score` self-play loop over searcher configurations.
export async function runMetaSearchLoop(opts: {
  moduleFiles?: readonly string[]
  targetNames?: readonly string[]
  rounds?: number
  maxNeighbors?: number
  llm?: LlmBackend
  state?: KnowledgeState
  library?: Library | null
  seeds?: readonly Strategy[]
} = {}): Promise<MetaOptReport> {
  const targetNames = [...(opts.targetNames ?? DEFAULT_LIVE_TARGETS)]
  const rounds = opts.rounds ?? 2
  const state = opts.state ?? loadKnowledge(RULES_PATH)
  const library = opts.library === undefined ? loadLibrary(LIBRARY_PATH) : opts.library
  // Default to offline cache-only backend (zero live API calls during meta-optimization!)
  const llm = opts.llm ?? new RecordingLlmBackend(new ClaudeCliBackend(), LLM_CACHE_PATH, { cacheOnly: true })

  const scorer = createDispMetaScorer()
  const workSession = wasmEvalBackend.createSession()
  try {
    const corpus = discoverAndProfileCorpus(workSession, opts.moduleFiles ?? DEFAULT_LIB_MODULES)
    const seen = new Set<string>()
    const history: MetaCandidateEval[] = []
    let best: MetaCandidateEval | undefined
    let poisonedControlScore: Score = 0

    const evalOne = async (round: number, strategy: Strategy, note: string): Promise<MetaCandidateEval | null> => {
      const k = strategyKey(strategy)
      if (seen.has(k)) return null
      seen.add(k)

      workSession.clearWasmMorphisms()
      const rep = await runCorpusStrategy(strategy, {
        moduleFiles: opts.moduleFiles,
        targetNames,
        llm,
        state: JSON.parse(JSON.stringify(state)) as KnowledgeState,
        library,
        registerLive: false,
        session: workSession,
        corpus,
      })
      const { spendUnits, outcomes, totalTokens } = reportToDispMetaInputs(rep)
      const dispMetaScore = scorer.eval(spendUnits, outcomes)

      // On the very first evaluation, also verify the tropical `+∞` unsoundness control in disp!
      if (history.length === 0) {
        const poisoned = reportToDispMetaInputs(rep, { poisonUnsound: true })
        poisonedControlScore = scorer.eval(poisoned.spendUnits, poisoned.outcomes)
      }

      const speedups = rep.targets.map(t => t.speedup).filter((x): x is number => x !== null)
      const meanSpeedup = speedups.length > 0 ? speedups.reduce((a, b) => a + b, 0) / speedups.length : 1
      const improved = rep.metaLoss.improved
      const accepted =
        dispMetaScore !== null && (!best || best.dispMetaScore === null || dispMetaScore < best.dispMetaScore)

      const rec: MetaCandidateEval = {
        round,
        strategy,
        dispMetaScore,
        spendUnits,
        totalTokens,
        spendMs: rep.metaLoss.totalSpendMs,
        improved,
        totalTargets: rep.targets.length,
        meanSpeedup,
        acceptedAsIncumbent: accepted,
        note,
      }
      history.push(rec)
      if (accepted) best = rec
      return rec
    }

    // Round 0: evaluate seed strategies (`egg-only`, `claude-only`, `egg+claude`)
    const seeds = opts.seeds ?? [STRATEGIES.egraphOnly, STRATEGIES.claudeOnly, STRATEGIES.combined]
    for (const s of seeds) {
      await evalOne(0, s, `seed strategy: ${s.name}`)
    }
    const initial = history.find(h => h.strategy.name === "egg+claude") ?? history[0]!

    // Rounds 1..rounds: coordinate mutations around current best incumbent
    for (let r = 1; r <= rounds; r++) {
      const curBest = best
      if (!curBest) break
      const allNeighbors = mutateStrategy(curBest.strategy, r)
      const neighbors = opts.maxNeighbors ? allNeighbors.slice(0, opts.maxNeighbors) : allNeighbors
      for (const { strategy, note } of neighbors) {
        await evalOne(r, strategy, note)
      }
    }

    return {
      targets: targetNames,
      rounds,
      initial,
      best: best ?? initial,
      poisonedControlScore,
      history,
    }
  } finally {
    await freeSession(workSession)
    await scorer.dispose()
  }
}

// ---- CLI entry point

function fmtMetaReport(m: MetaOptReport): string {
  const lines: string[] = []
  lines.push(`# Step 4: Disp-Native \`meta_score\` Self-Play`)
  lines.push(``)
  lines.push(`## Searcher Meta-Optimization (scored by disp \`lib/search/scorer.disp:Score.total\` across ${m.targets.length} targets)`)
  lines.push(`- Poisoned unsound searcher control: \`meta_score\` = **${m.poisonedControlScore === null ? "None (+∞, rejected)" : m.poisonedControlScore}**`)
  lines.push(`- Initial (\`${m.initial.strategy.name}\`): disp \`meta_score\` = **${m.initial.dispMetaScore}**, spend=${m.initial.spendMs.toFixed(0)}ms, tokens=${m.initial.totalTokens}, improved=${m.initial.improved}/${m.initial.totalTargets}`)
  lines.push(`- Best (\`${m.best.strategy.name}\`): disp \`meta_score\` = **${m.best.dispMetaScore}**, spend=${m.best.spendMs.toFixed(0)}ms, tokens=${m.best.totalTokens}, improved=${m.best.improved}/${m.best.totalTargets}, mean speedup=${m.best.meanSpeedup.toFixed(1)}×`)
  lines.push(``)
  lines.push(`| round | strategy | disp \`meta_score\` | spend ms | tokens | improved | mean speedup | best? | note |`)
  lines.push(`|---|---|---|---|---|---|---|---|---|`)
  for (const h of m.history) {
    lines.push(
      `| ${h.round} | ${h.strategy.name} | ${h.dispMetaScore ?? "+∞"} | ${h.spendMs.toFixed(0)} | ${h.totalTokens} | ${h.improved}/${h.totalTargets} | ${h.meanSpeedup.toFixed(1)}× | ${h.acceptedAsIncumbent ? "★" : ""} | ${h.note} |`,
    )
  }
  return lines.join("\n")
}

if (process.argv[1] && import.meta.url.endsWith(process.argv[1].split("/").pop()!)) {
  if (!wasmEvalAvailable()) {
    console.error(`wasm-eval artifact missing: ${wasmEvalArtifactPath()}`)
    process.exit(1)
  }
  const limIdx = process.argv.indexOf("--limit")
  const limit = limIdx >= 0 ? Number(process.argv[limIdx + 1]) : DEFAULT_LIVE_TARGETS.length
  const metaRep = await runMetaSearchLoop({ targetNames: DEFAULT_LIVE_TARGETS.slice(0, limit), rounds: 2 })
  console.log(fmtMetaReport(metaRep))
}
