// Layer 1: Tropical semiring Score = Option(Nat) (number | null where null = +∞ invalid),
// lifted provenance RichScore, Loss, and the joint approximation Tower (L_0 <= L_1 <= ... <= L).
//
// In the tropical min-plus semiring:
//   - Some(c) = valid with finite cost c (lower is better)
//   - None    = +∞ (invalid / infeasible)
//   - choice  (⊕) = min,  identity None
//   - combine (⊗) = add,  identity Some(0), absorbing None
//
// Both refutation (L_i(x) == null) and branch-and-bound cost pruning (L_i(x) >= B) collapse into
// a single test: `scoreGe(score, incumbent)`.

import type { CertKind } from "./verifier.js"

/// Tropical score: finite non-negative cost, or `null` (+∞ = invalid / infeasible).
export type Score = number | null

export const INF: Score = null

/// Tropical combine (⊗): add costs; `null` (+∞) absorbs.
export function scoreAdd(a: Score, b: Score): Score {
  if (a === null || b === null) return null
  return a + b
}

/// Tropical choice (⊕): minimum cost; `null` (+∞) is identity.
export function scoreMin(a: Score, b: Score): Score {
  if (a === null) return b
  if (b === null) return a
  return a <= b ? a : b
}

/// Pointwise order in Option(Nat): `Some(a) <= Some(b) <= None (+∞)`.
export function scoreLe(a: Score, b: Score): boolean {
  if (b === null) return true
  if (a === null) return false
  return a <= b
}

/// Unified pruning predicate: `a >= b` (true iff `a` is `null` (+∞) OR finite `a >= b`).
/// When `b` is the incumbent valid score `B`, `scoreGe(L_i(x), B)` prunes both invalid AND
/// provably-no-faster candidates before running expensive higher levels of the tower.
export function scoreGe(a: Score, b: Score): boolean {
  if (a === null) return true
  if (b === null) return false
  return a >= b
}

/// Scale a Score by a positive call-frequency weight N: `N * Some(c) = Some(N * c)`, `N * ∞ = ∞`.
export function scoreScale(n: number, s: Score): Score {
  return s === null ? null : n * s
}

export interface Counterexample {
  args: string
  expected: string
  got: string
  status: string
}

export type FailureKind = "parse" | "lower" | "counterexample" | "kernel" | "timeout" | "slow" | "other"

/// Provenance-lifted carrier (`RichScore`) with forgetful homomorphism `forget(r) -> Score`.
export type RichScore =
  | {
      ok: true
      cost: number
      stage: string
      certKind?: CertKind
      ops?: number
      misses?: number
      jitNs?: number
      v8Ns?: number
      rulesUsed?: string[]
      explanations?: string[]
    }
  | {
      ok: false
      stage: string
      kind: FailureKind
      reason: string
      counterexample?: Counterexample
    }

/// Forgetful semiring homomorphism: `Ok(c, blame) -> Some(c)`, `Err(reason) -> None (+∞)`.
export const forget = (r: RichScore): Score => (r.ok ? r.cost : null)

export const okScore = (cost: number, stage: string, extra: Partial<Extract<RichScore, { ok: true }>> = {}): RichScore => ({
  ok: true,
  cost,
  stage,
  ...extra,
})

export const errScore = (
  stage: string,
  kind: FailureKind,
  reason: string,
  counterexample?: Counterexample,
): RichScore => ({
  ok: false,
  stage,
  kind,
  reason,
  ...(counterexample ? { counterexample } : {}),
})

/// One level in a joint approximation tower `L_0 <= L_1 <= ... <= L`.
export interface TowerLevel<Cand> {
  readonly name: string
  /// True iff `L_i <= L` is an exact lower bound (safe for hard `>= B` pruning);
  /// false if `L_i` is a calibrated heuristic surrogate (prunes only `null`, ranks finite values).
  readonly exactLowerBound: boolean
  evaluate(cand: Cand, incumbent: Score): Promise<RichScore>
}

export interface TowerResult {
  score: Score
  rich: RichScore
  stoppedAt: string
  prunedByCost: boolean
  levelMs: Record<string, number>
}

/// Evaluate a candidate up a joint approximation tower `[L_0, L_1, ..., L]`.
/// Stops immediately on any `null` (+∞) failure OR whenever an exact lower bound reaches `>= incumbent`.
export async function evalTower<Cand>(
  levels: readonly TowerLevel<Cand>[],
  cand: Cand,
  incumbent: Score,
): Promise<TowerResult> {
  const levelMs: Record<string, number> = {}
  let lastRich: RichScore = errScore("empty", "other", "empty tower")
  for (let i = 0; i < levels.length; i++) {
    const lv = levels[i]
    const t0 = performance.now()
    const rich = await lv.evaluate(cand, incumbent)
    levelMs[lv.name] = (levelMs[lv.name] ?? 0) + (performance.now() - t0)
    lastRich = rich
    const s = forget(rich)
    if (s === null) {
      return { score: null, rich, stoppedAt: lv.name, prunedByCost: false, levelMs }
    }
    const isTop = i === levels.length - 1
    if (!isTop && lv.exactLowerBound && scoreGe(s, incumbent)) {
      return {
        score: s,
        rich: errScore(lv.name, "slow", `lower bound ${s.toFixed(2)} >= incumbent ${incumbent}`),
        stoppedAt: lv.name,
        prunedByCost: true,
        levelMs,
      }
    }
  }
  return { score: forget(lastRich), rich: lastRich, stoppedAt: levels[levels.length - 1]?.name ?? "none", prunedByCost: false, levelMs }
}

/// Tropical MetaLoss over a held-out suite of problems:
///   MetaLoss(S) = ⨂_{(L, N)} (Some(spend) ⊗ N · L(S(L, B)))
/// Returns `null` (+∞) if ANY returned solution is unsound (`finalScore === null`).
export interface MetaProblemOutcome {
  target: string
  weight: number
  spendMs: number
  baselineScore: Score
  finalScore: Score
  solvedBy: string
}

export interface MetaLossReport {
  /// Tropical MetaLoss (null = +∞ if any unsound solution was accepted!).
  totalMetaLoss: Score
  /// Same sum for unmodified baselines (spend = 0), for clean comparison.
  baselineTotal: Score
  netSavings: number | null
  improved: number
  unchanged: number
  unsound: number
  totalSpendMs: number
  outcomes: MetaProblemOutcome[]
}

export function computeMetaLoss(outcomes: MetaProblemOutcome[]): MetaLossReport {
  let totalMetaLoss: Score = 0
  let baselineTotal: Score = 0
  let improved = 0
  let unchanged = 0
  let unsound = 0
  let totalSpendMs = 0
  for (const o of outcomes) {
    totalSpendMs += o.spendMs
    const basePart = scoreScale(o.weight, o.baselineScore)
    baselineTotal = scoreAdd(baselineTotal, basePart)
    if (o.finalScore === null) {
      unsound++
      totalMetaLoss = null
    } else {
      const part = scoreAdd(o.spendMs, scoreScale(o.weight, o.finalScore))
      totalMetaLoss = scoreAdd(totalMetaLoss, part)
      if (o.baselineScore !== null && o.finalScore < o.baselineScore) improved++
      else unchanged++
    }
  }
  const netSavings =
    totalMetaLoss !== null && baselineTotal !== null ? baselineTotal - totalMetaLoss : null
  return { totalMetaLoss, baselineTotal, netSavings, improved, unchanged, unsound, totalSpendMs, outcomes }
}
