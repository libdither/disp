// Layer 2: Shared Archive (per-Loss blackboard) and Persistent KnowledgeState (cross-Loss rules +
// LILO-style AutoDoc templates), plus the serializable Strategy config for MetaLoss evaluation.

import { existsSync, readFileSync, writeFileSync } from "node:fs"
import type { WasmEgraphRule } from "../../../src/eval/wasm-eval.js"
import type { WFunc } from "./ast.js"
import { formatWFunc, instrCount } from "./ast.js"
import { scoreGe, type Counterexample, type RichScore, type Score, type TowerResult } from "./score.js"

/// Two-tier rewrite rule entry persisted in `rules.json` (Enumo soundness discipline):
///   - `certified: true`  — proved once (or derived from certified rules); safe for proof traces.
///   - `certified: false` — fuzzed/speculative; usable ONLY in untrusted search e-graphs whose
///                          extracted candidate must still pass the full Tower independently.
export interface RuleEntry {
  name: string
  lhs: string
  rhs: string
  certified: boolean
  doc: string
  domain: "u64" | "tree" | "mixed"
  verifiedInputs: number
  source: "core" | "llm" | "distilled"
}

/// LILO-style AutoDoc entry describing a learned pattern or verified library winner for LLM prompts.
export interface AutoDocEntry {
  id: string
  name: string
  summary: string
  example: string
  arity: number
  isTree: boolean
  ops: number
}

/// Cross-Loss persistent knowledge base (`rules.json`).
export interface KnowledgeState {
  version: 1
  rules: RuleEntry[]
  docs: Record<string, AutoDocEntry>
}

export const emptyKnowledge = (): KnowledgeState => ({ version: 1, rules: [], docs: {} })

export function loadKnowledge(path: string): KnowledgeState {
  if (!existsSync(path)) return emptyKnowledge()
  const raw = JSON.parse(readFileSync(path, "utf8")) as Partial<KnowledgeState>
  return {
    version: 1,
    rules: Array.isArray(raw.rules) ? raw.rules : [],
    docs: raw.docs && typeof raw.docs === "object" ? raw.docs : {},
  }
}

export function saveKnowledge(path: string, state: KnowledgeState): void {
  writeFileSync(path, JSON.stringify(state, null, 2) + "\n", "utf8")
}

/// Convert `KnowledgeState.rules` into the N-API `WasmEgraphRule[]` expected by `wasmEgraphOptimize`.
export function toEgraphRules(state: KnowledgeState, certifiedOnly: boolean): WasmEgraphRule[] {
  return state.rules
    .filter(r => !certifiedOnly || r.certified)
    .map(r => ({ name: r.name, lhs: r.lhs, rhs: r.rhs, certified: r.certified }))
}

/// Render a compact LILO-style AutoDoc digest for inclusion in `fable` / `opus` prompts.
export function formatAutoDocDigest(state: KnowledgeState, maxDocs = 10, maxRules = 12): string {
  const lines: string[] = []
  const docs = Object.values(state.docs).slice(0, maxDocs)
  if (docs.length > 0) {
    lines.push("Verified library patterns (reuse these idioms):")
    for (const d of docs) {
      const kind = d.isTree ? "WTFunc" : "WFunc"
      lines.push(`  - ${d.name} (${kind}, arity=${d.arity}, ${d.ops} ops): ${d.summary} :: ${d.example}`)
    }
  }
  const rules = state.rules.slice(0, maxRules)
  if (rules.length > 0) {
    lines.push("Known algebraic/tree rewrite rules:")
    for (const r of rules) {
      const tag = r.certified ? "certified" : "fuzzed"
      lines.push(`  - [${tag}] ${r.name}: ${r.lhs} => ${r.rhs}${r.doc ? ` (${r.doc})` : ""}`)
    }
  }
  return lines.join("\n")
}

export interface EgraphWeightConfig {
  opWeight?: number
  mulWeight?: number
  divWeight?: number
  ifWeight?: number
  treeAllocWeight?: number
  treeEqWeight?: number
}

/// Serializable Strategy configuration — the object MetaLoss evaluates and compares.
export interface Strategy {
  name: string
  useEnumLibrary: boolean
  enumMaxProposals?: number
  useEgraph: boolean
  useRepSwap?: boolean
  useFable: boolean
  useOpus: boolean
  polishWithEgraph: boolean
  certifiedRulesOnly: boolean
  fableRounds: number
  opusRounds: number
  egraphIterLimit: number
  egraphNodeLimit: number
  egraphWeights?: EgraphWeightConfig
  /// Stop escalating to heavier tiers once a verified winner beats baseline by at least this factor.
  targetSpeedup: number
}

export const STRATEGIES: Record<string, Strategy> = {
  egraphOnly: {
    name: "egg-only",
    useEnumLibrary: true,
    useEgraph: true,
    useFable: false,
    useOpus: false,
    polishWithEgraph: true,
    certifiedRulesOnly: false,
    fableRounds: 0,
    opusRounds: 0,
    egraphIterLimit: 20,
    egraphNodeLimit: 4_000,
    targetSpeedup: 1.5,
  },
  claudeOnly: {
    name: "claude-only",
    useEnumLibrary: false,
    useEgraph: false,
    useFable: true,
    useOpus: true,
    polishWithEgraph: false,
    certifiedRulesOnly: true,
    fableRounds: 2,
    opusRounds: 2,
    egraphIterLimit: 20,
    egraphNodeLimit: 4_000,
    targetSpeedup: 1.5,
  },
  combined: {
    name: "egg+claude",
    useEnumLibrary: true,
    useEgraph: true,
    useFable: true,
    useOpus: true,
    polishWithEgraph: true,
    certifiedRulesOnly: false,
    fableRounds: 2,
    opusRounds: 2,
    egraphIterLimit: 20,
    egraphNodeLimit: 4_000,
    targetSpeedup: 1.5,
  },
  reprAware: {
    name: "repr+egg",
    useEnumLibrary: true,
    useEgraph: true,
    useRepSwap: true,
    useFable: false,
    useOpus: false,
    polishWithEgraph: true,
    certifiedRulesOnly: false,
    fableRounds: 0,
    opusRounds: 0,
    egraphIterLimit: 20,
    egraphNodeLimit: 4_000,
    targetSpeedup: 1.5,
  },
}

// ---- Per-Loss Blackboard Archive

export interface Incumbent {
  fn: WFunc
  progHandle: number
  score: number
  rich: Extract<RichScore, { ok: true }>
  worker: string
  round: number
  label?: string
}

export interface AttemptRecord {
  worker: string
  round: number
  code: string
  opsBeforePolish: number
  opsAfterPolish: number
  polishRules: string[]
  result: TowerResult
  ms: number
  tokens?: number
  label?: string
}

export class Archive {
  readonly target: string
  readonly baselineScore: Score
  incumbent: Incumbent | null = null
  readonly counterexamples: Counterexample[] = []
  readonly history: AttemptRecord[] = []
  readonly #seen = new Set<string>()
  readonly #ceKeys = new Set<string>()
  totalTokens = 0
  totalMs = 0

  constructor(target: string, baselineScore: Score = null) {
    this.target = target
    this.baselineScore = baselineScore
  }

  /// Current upper bound `B` for unified pruning (`L_i(x) >= B`).
  threshold(): Score {
    return this.incumbent ? this.incumbent.score : this.baselineScore
  }

  /// Returns true if `code` has not been attempted yet in this Archive.
  markSeen(fn: WFunc): boolean {
    const k = `${fn.isTree ? "T" : "W"}:${fn.arity}:${fn.numLocals}:${fn.memWords}:${formatWFunc(fn)}`
    if (this.#seen.has(k)) return false
    this.#seen.add(k)
    return true
  }

  addCounterexample(ce: Counterexample): boolean {
    const k = `${ce.args}::${ce.expected}`
    if (this.#ceKeys.has(k)) return false
    this.#ceKeys.add(k)
    this.counterexamples.push(ce)
    return true
  }

  record(
    worker: string,
    round: number,
    fn: WFunc,
    progHandle: number,
    result: TowerResult,
    ms: number,
    meta: { opsBeforePolish?: number; polishRules?: string[]; tokens?: number; label?: string } = {},
  ): boolean {
    this.totalMs += ms
    if (meta.tokens) this.totalTokens += meta.tokens
    const opsAfter = instrCount(fn)
    this.history.push({
      worker,
      round,
      code: formatWFunc(fn),
      opsBeforePolish: meta.opsBeforePolish ?? opsAfter,
      opsAfterPolish: opsAfter,
      polishRules: meta.polishRules ?? [],
      result,
      ms,
      tokens: meta.tokens,
      ...(meta.label ? { label: meta.label } : {}),
    })
    if (!result.rich.ok && result.rich.counterexample) {
      this.addCounterexample(result.rich.counterexample)
    }
    if (result.rich.ok && !scoreGe(result.score, this.threshold())) {
      this.incumbent = {
        fn,
        progHandle,
        score: result.rich.cost,
        rich: result.rich,
        worker,
        round,
        ...(meta.label ? { label: meta.label } : {}),
      }
      return true
    }
    return false
  }

  /// True once we have a verified incumbent beating baseline by at least `targetSpeedup`.
  satisfied(targetSpeedup: number): boolean {
    if (!this.incumbent) return false
    if (this.baselineScore === null) return true
    return this.baselineScore / Math.max(this.incumbent.score, 1e-6) >= targetSpeedup
  }

  /// Recent failure summaries for CEGIS feedback into LLM workers.
  recentFailures(max = 3): string[] {
    return this.history
      .filter(h => !h.result.rich.ok)
      .slice(-max)
      .map(h => {
        const r = h.result.rich
        if (r.ok) return ""
        const ce = r.counterexample
          ? ` | counterexample args=${r.counterexample.args} expected=${r.counterexample.expected} got=${r.counterexample.got} (${r.counterexample.status})`
          : ""
        return `[${h.worker} r${h.round}] ${h.code} -> FAILED at ${r.stage} (${r.kind}): ${r.reason}${ce}`
      })
  }
}
