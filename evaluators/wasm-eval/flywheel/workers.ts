// Layer 3: Pluggable Untrusted Workers (`EggWorker`, `EnumLibraryWorker`, `ClaudeWorker`) and
// combinators (`cascade`, `polish`, `cegis`) operating over the shared Archive & Tower.

import type { WasmEvalSession, WasmEgraphOpts } from "../../../src/eval/wasm-eval.js"
import { formatWFunc, instrCount, readWFunc, treeBuilder, type WFunc } from "./ast.js"
import {
  Archive,
  formatAutoDocDigest,
  toEgraphRules,
  type KnowledgeState,
  type Strategy,
} from "./archive.js"
import {
  certifyRulesWithKernel,
  distillRules,
  recordAutoDoc,
  verifyDispProof,
  type CandidateRule,
} from "./distill.js"
import type { Library } from "./library.js"
import type { ClaudeModel, LlmBackend } from "./llm-proposer.js"
import { coldProposer, libraryProposer } from "./proposer.js"
import { errScore, evalTower, type Score, type TowerLevel, type TowerResult } from "./score.js"

/// Glass-box view of a Loss (`Pair(T, C)`) passed to any Worker.
export interface ProblemView {
  readonly name: string
  readonly arity: number
  readonly isTree: boolean
  readonly dispSource: string
  readonly typeSig?: string
  readonly baselineFn?: WFunc
  readonly baselineScore: Score
  readonly weight: number
  readonly tower: readonly TowerLevel<WFunc>[]
}

export interface WorkerContext {
  readonly session: WasmEvalSession
  readonly problem: ProblemView
  readonly archive: Archive
  readonly state: KnowledgeState
  readonly strategy: Strategy
  readonly library?: Library
  readonly fuzzRuleInputs?: number
  readonly certifyDistilledRules?: boolean
}

export interface WorkerOutcome {
  readonly worker: string
  readonly attempts: number
  readonly improved: boolean
  readonly ms: number
  readonly tokens: number
  readonly distilledRules: number
  readonly rejectedRules: number
}

export interface Worker {
  readonly name: string
  run(ctx: WorkerContext): Promise<WorkerOutcome>
}

// ---- Shared polish + Tower submission helper

function egraphOptsFor(ctx: WorkerContext): WasmEgraphOpts {
  const w = ctx.strategy.egraphWeights
  return {
    certifiedOnly: ctx.strategy.certifiedRulesOnly,
    iterLimit: ctx.strategy.egraphIterLimit,
    nodeLimit: ctx.strategy.egraphNodeLimit,
    extraRules: toEgraphRules(ctx.state, ctx.strategy.certifiedRulesOnly),
    opWeight: w?.opWeight,
    mulWeight: w?.mulWeight,
    divWeight: w?.divWeight,
    ifWeight: w?.ifWeight,
    treeAllocWeight: w?.treeAllocWeight,
    treeEqWeight: w?.treeEqWeight,
  }
}

export function polishWithEgg(
  ctx: WorkerContext,
  fn: WFunc,
): { fn: WFunc; progHandle: number; changed: boolean; opsBefore: number; opsAfter: number; rulesUsed: string[]; explanations: string[] } {
  const b = treeBuilder(ctx.session)
  const rawHandle = b.func(fn)
  const opsBefore = instrCount(fn)
  const rep = ctx.session.wasmEgraphOptimize(rawHandle, egraphOptsFor(ctx))
  if (!rep || !rep.changed) {
    return { fn, progHandle: rawHandle, changed: false, opsBefore, opsAfter: opsBefore, rulesUsed: [], explanations: [] }
  }
  const decoded = readWFunc(ctx.session, rep.progHandle)
  if (!decoded) {
    return { fn, progHandle: rawHandle, changed: false, opsBefore, opsAfter: opsBefore, rulesUsed: [], explanations: [] }
  }
  return {
    fn: decoded,
    progHandle: rep.progHandle,
    changed: true,
    opsBefore: rep.opsBefore,
    opsAfter: rep.opsAfter,
    rulesUsed: rep.rulesUsed,
    explanations: rep.explanations,
  }
}

async function submitCandidate(
  ctx: WorkerContext,
  workerName: string,
  round: number,
  rawFn: WFunc,
  opts: { polish?: boolean; tokens?: number; ms?: number; summary?: string } = {},
): Promise<{ improved: boolean; result: TowerResult; finalFn: WFunc; polishRules: string[] }> {
  const t0 = performance.now()
  const opsBeforePolish = instrCount(rawFn)
  let fn = rawFn
  let progHandle = treeBuilder(ctx.session).func(rawFn)
  let polishRules: string[] = []
  if (opts.polish) {
    const p = polishWithEgg(ctx, rawFn)
    fn = p.fn
    progHandle = p.progHandle
    polishRules = p.rulesUsed
  }
  if (!ctx.archive.markSeen(fn)) {
    const dup: TowerResult = {
      score: null,
      rich: errScore("dedup", "other", "duplicate candidate already evaluated"),
      stoppedAt: "dedup",
      prunedByCost: false,
      levelMs: {},
    }
    return { improved: false, result: dup, finalFn: fn, polishRules }
  }
  const result = await evalTower(ctx.problem.tower, fn, ctx.archive.threshold())
  const totalMs = (opts.ms ?? 0) + (performance.now() - t0)
  const improved = ctx.archive.record(workerName, round, fn, progHandle, result, totalMs, {
    opsBeforePolish,
    polishRules,
    tokens: opts.tokens,
  })
  if (improved && opts.summary) {
    recordAutoDoc(ctx.state, ctx.problem.name, fn, opts.summary)
  }
  return { improved, result, finalFn: fn, polishRules }
}

// ---- Worker 1: Rust `egg 0.11` E-Graph Worker (Horizontal moves inside T)

export class EggWorker implements Worker {
  readonly name = "egg"

  async run(ctx: WorkerContext): Promise<WorkerOutcome> {
    const t0 = performance.now()
    const seed = ctx.archive.incumbent?.fn ?? ctx.problem.baselineFn
    if (!seed) {
      return { worker: this.name, attempts: 0, improved: false, ms: 0, tokens: 0, distilledRules: 0, rejectedRules: 0 }
    }
    const p = polishWithEgg(ctx, seed)
    if (!p.changed) {
      return { worker: this.name, attempts: 0, improved: false, ms: performance.now() - t0, tokens: 0, distilledRules: 0, rejectedRules: 0 }
    }
    const sub = await submitCandidate(ctx, this.name, 0, p.fn, {
      polish: false,
      summary: `egg-saturated (${p.rulesUsed.slice(0, 3).join(", ")})`,
    })
    return {
      worker: this.name,
      attempts: 1,
      improved: sub.improved,
      ms: performance.now() - t0,
      tokens: 0,
      distilledRules: 0,
      rejectedRules: 0,
    }
  }
}

// ---- Worker 2: Enumerator + Library Template Worker (Small programs)

export class EnumLibraryWorker implements Worker {
  readonly name = "enum+lib"
  readonly maxProposals: number
  constructor(maxProposals = 3500) {
    this.maxProposals = maxProposals
  }

  async run(ctx: WorkerContext): Promise<WorkerOutcome> {
    const t0 = performance.now()
    const { problem, library } = ctx
    if (problem.arity < 1 || problem.arity > 2) {
      return { worker: this.name, attempts: 0, improved: false, ms: 0, tokens: 0, distilledRules: 0, rejectedRules: 0 }
    }
    const gen = library
      ? libraryProposer(library, { arity: problem.arity, tree: problem.isTree })
      : coldProposer({ arity: problem.arity, tree: problem.isTree })

    let attempts = 0
    let improved = false
    for (let i = 0; i < this.maxProposals; i++) {
      const next = gen.next()
      if (next.done) break
      attempts++
      const cand = next.value
      const sub = await submitCandidate(ctx, this.name, 0, cand.fn, {
        polish: ctx.strategy.polishWithEgraph,
        summary: `enumerated (${cand.family}, ${instrCount(cand.fn)} ops)`,
      })
      if (sub.improved) {
        improved = true
        break
      }
    }
    return { worker: this.name, attempts, improved, ms: performance.now() - t0, tokens: 0, distilledRules: 0, rejectedRules: 0 }
  }
}

// ---- Worker 3: Claude CLI (`fable` / `opus`) + CEGIS + E-Graph Polish + Rule Distillation

export class ClaudeWorker implements Worker {
  readonly name: string
  readonly model: ClaudeModel
  readonly maxRounds: number
  readonly backend: LlmBackend

  constructor(backend: LlmBackend, model: ClaudeModel, maxRounds = 2) {
    this.backend = backend
    this.model = model
    this.maxRounds = maxRounds
    this.name = `claude:${model}`
  }

  async run(ctx: WorkerContext): Promise<WorkerOutcome> {
    const t0 = performance.now()
    let attempts = 0
    let improved = false
    let tokens = 0
    let cachedLlmMs = 0
    let distilledRules = 0
    let rejectedRules = 0

    for (let round = 1; round <= this.maxRounds; round++) {
      const baseSummary = ctx.archive.incumbent
        ? `current best ${ctx.archive.incumbent.score.toFixed(1)} (${formatWFunc(ctx.archive.incumbent.fn)})`
        : ctx.problem.baselineScore !== null
          ? `disp spec baseline cost ${ctx.problem.baselineScore.toFixed(1)}`
          : "disp spec (unmeasured)"

      const resp = await this.backend.propose({
        model: this.model,
        effort: this.model === "opus" ? "high" : "medium",
        target: ctx.problem.name,
        arity: ctx.problem.arity,
        isTree: ctx.problem.isTree,
        dispSource: ctx.problem.dispSource,
        typeSig: ctx.problem.typeSig,
        baselineSummary: baseSummary,
        autoDocDigest: formatAutoDocDigest(ctx.state),
        failures: ctx.archive.recentFailures(3),
        round,
      })
      tokens += resp.tokens
      if (resp.cached) cachedLlmMs += resp.ms
      attempts++

      // Always fuzz-validate any candidate rewrite rules (even if the full program fails!),
      // and promote any straight-line rules that disp's kernel proves to `certified: true`.
      if (resp.candidateRules.length > 0) {
        const d = distillRules(ctx.session, ctx.state, resp.candidateRules, ctx.fuzzRuleInputs ?? 1000)
        if (d.accepted.length > 0 && ctx.certifyDistilledRules) {
          certifyRulesWithKernel(ctx.session, d.accepted)
        }
        distilledRules += d.accepted.length
        rejectedRules += d.rejected.length
      }

      if (!resp.program) {
        ctx.archive.record(
          this.name,
          round,
          { arity: ctx.problem.arity, numLocals: 0, memWords: 0, body: [], ...(ctx.problem.isTree ? { isTree: true } : {}) },
          treeBuilder(ctx.session).leaf,
          {
            score: null,
            rich: errScore("llm-parse", "parse", resp.rawError ?? "invalid program JSON"),
            stoppedAt: "llm-parse",
            prunedByCost: false,
            levelMs: {},
          },
          resp.ms,
          { tokens: resp.tokens },
        )
        continue
      }

      const sub = await submitCandidate(ctx, this.name, round, resp.program, {
        polish: ctx.strategy.polishWithEgraph,
        tokens: resp.tokens,
        ms: resp.ms,
        summary: resp.summary || `${this.model} synthesized (${instrCount(resp.program)} ops)`,
      })
      if (sub.improved) {
        if (resp.dispProof && ctx.archive.incumbent) {
          const check = verifyDispProof(ctx.session, resp.dispProof)
          if (check.accepted) {
            ctx.archive.incumbent.rich.certKind = resp.dispProof.kind
          }
        }
        improved = true
        if (ctx.archive.satisfied(ctx.strategy.targetSpeedup)) break
      }
    }

    return {
      worker: this.name,
      attempts,
      improved,
      ms: performance.now() - t0 + cachedLlmMs,
      tokens,
      distilledRules,
      rejectedRules,
    }
  }
}

// ---- Combinator: Cascade (run cheap workers first; escalate only if not satisfied)

export async function runCascade(ctx: WorkerContext, workers: readonly Worker[]): Promise<WorkerOutcome[]> {
  const outcomes: WorkerOutcome[] = []
  for (const w of workers) {
    if (ctx.archive.satisfied(ctx.strategy.targetSpeedup)) break
    outcomes.push(await w.run(ctx))
  }
  return outcomes
}

/// Build the default worker cascade prescribed by `ctx.strategy`.
export function buildStrategyWorkers(strategy: Strategy, llm?: LlmBackend): Worker[] {
  const ws: Worker[] = []
  if (strategy.useEgraph) ws.push(new EggWorker())
  if (strategy.useEnumLibrary) ws.push(new EnumLibraryWorker(strategy.enumMaxProposals ?? 2500))
  if (llm && strategy.useFable && strategy.fableRounds > 0) ws.push(new ClaudeWorker(llm, "fable", strategy.fableRounds))
  if (llm && strategy.useOpus && strategy.opusRounds > 0) ws.push(new ClaudeWorker(llm, "opus", strategy.opusRounds))
  return ws
}

export type { CandidateRule }
