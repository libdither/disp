// Busy Horizon credence model v0 (two-hump log-axis mixture).
// Pure functions, zero external dependencies — shared by /status UI and tests.
//
// Separates two distinct quantities:
//   - N_T : true minimal independence threshold (may be small if a tiny Collatz-like
//           "cryptid" machine is already independent of T)
//   - G_T : smallest explicit contradiction-search program (what code-golfing converges to)
//
// P(N_T <= x) = w * E(x)/E(U*) + (1 - w) * max_{T' >= T} G_tilde_{T'}(x)
//
// Sources (as of 2026-12-09):
//   - TM bounds: bbchallenge Logical_independence wiki (NF 159, ZF 171, NF+CS 181, ZFC+I3 276;
//     direct PA 184, Z2 245, Mahlo 352, Woodin 450; solved frontier L=6, Goldbach floor F=25)
//   - BT / BLC verified exact disp hunters (M2_X): 470-node compressed DAG decoder
//     reconstructing bit-identical hash-consed C_X (186/186 tree-eval + 400/400 BLC checks)
//   - BLC floor: Tromp self-interpreter 206 bits; 1-Con(ZFC) BLC record-holder 3,213 bits; L=37

export type CredenceModelKey = 'tm' | 'blc' | 'bt'
export type BoundBasis = 'exact' | 'equiv'

export interface BoundRecord {
  U: number
  k?: number
}

export interface TierBoundSpec {
  records: BoundRecord[]
  direct?: number
  refTick?: number
}

export interface CredenceCdf {
  cdf: (x: number) => number
  early: (x: number) => number
  late: (x: number) => number
  L: number
  Ustar: number
}

export const BOUNDS_AS_OF = '2026-12-09'

/** Program information in bits for each model of computation. */
export const MODEL_INFO: Record<CredenceModelKey, (n: number) => number> = {
  tm: n => 2 * n * Math.log2(4 * n + 4),
  blc: n => n,
  bt: n => n * (Math.log2(Math.max(n, 2)) + 1.44),
}

/** Early-takeoff power-law exponent: median at 1.66x the solved frontier's information (~9 TM states). */
export const EARLY_LAMBDA = Math.log(2) / Math.log(1.66)

export function earlyCdf(model: CredenceModelKey, L: number): (x: number) => number {
  const iL = MODEL_INFO[model](L)
  return x => (x < L ? 0 : 1 - Math.pow(MODEL_INFO[model](x) / iL, -EARLY_LAMBDA))
}

/**
 * Explicit-witness ("golf limit") CDF for one upper-bound record U with soft floor F.
 * Log-shrink S = ln(U / G) ~ Gamma(shape 2, mean ln(U / F) / 2), tightened by k failed
 * serious golf attempts (conjugate update rate += k / s0).
 */
export function lateCdf1(U: number, F: number, k = 0, s0 = 0.25): (x: number) => number {
  const denom = Math.log(Math.max(U / F, 1.05))
  const rate = 4 / denom + k / s0
  return x => {
    if (x >= U) return 1
    if (x <= 0) return 0
    const xi = rate * Math.log(U / x)
    return (1 + xi) * Math.exp(-xi)
  }
}

/** Two-hump marginal CDF for a tier using the quantile envelope over theories T' >= T. */
export function tierCdf(opts: {
  model: CredenceModelKey
  L: number
  F: number
  records: BoundRecord[]
  w: number
  k?: number
}): CredenceCdf {
  const { model, L, F, records, w, k = 0 } = opts
  const Ustar = Math.min(...records.map(r => r.U))
  const fe = earlyCdf(model, L)
  const feU = Math.max(1e-12, fe(Ustar))
  const lates = records.map(r => {
    const f = lateCdf1(r.U, F, (r.k ?? 0) + k)
    const fl = f(L)
    const span = Math.max(1e-12, 1 - fl)
    return (x: number) => Math.max(0, (f(x) - fl) / span)
  })
  const late = (x: number) => (x >= Ustar ? 1 : Math.max(...lates.map(f => f(x))))
  const early = (x: number) => (x >= Ustar ? 1 : fe(x) / feU)
  const cdf = (x: number) => (x < L ? 0 : w * early(x) + (1 - w) * late(x))
  return { cdf, early, late, L, Ustar }
}

/** Smallest integer n in [L, U*] with cdf(n + 0.5) >= p. */
export function credenceQuantile(c: CredenceCdf, p: number): number {
  let lo = c.L
  let hi = c.Ustar
  while (lo < hi) {
    const mid = Math.floor((lo + hi) / 2)
    if (c.cdf(mid + 0.5) >= p) hi = mid
    else lo = mid + 1
  }
  return lo
}

/** Credence density per unit of bar length across K equal cells on log-axis [axisLo, axisHi]. */
export function densityCells(c: CredenceCdf, axisLo: number, axisHi: number, K = 28): number[] {
  const logLo = Math.log(axisLo)
  const logSpan = Math.log(axisHi / axisLo)
  const out: number[] = []
  for (let i = 0; i < K; i++) {
    const a = Math.exp(logLo + (i / K) * logSpan)
    const b = Math.exp(logLo + ((i + 1) / K) * logSpan)
    const mass = Math.max(0, c.cdf(Math.min(b, c.Ustar)) - c.cdf(Math.max(a, c.L)))
    out.push(mass * K)
  }
  return out
}

// ── Verified Bounds Tables (2026-12-09) ─────────────────────────────────────

export const TM_BOUNDS = {
  NF: 159,
  ZF: 171,
  nMahlo: 181,
  I3: 276,
} as const

export const TM_DIRECT: Partial<Record<number, number>> = {
  2: 184, // PA (rank 2 = H_IND)
  7: 245, // Z2 (rank 7 = H_IMPRED)
  11: 352, // ZFC + Mahlo (rank 11 = H_LC_MAHLO)
  13: 450, // ZFC + Woodin (rank 13 = H_WOODIN)
}

/** Verified exact-disp golfed bug-hunters M2_X (unshared plain tree-calculus nodes). */
export const BT_EXACT_M2: Record<number, number> = {
  0: 85229,
  1: 102806,
  2: 118179,
  3: 145907,
  4: 158135,
  5: 161917,
  6: 163702,
  7: 166356,
  9: 168743,
  10: 170755,
  11: 171738,
  12: 172785,
  13: 173854,
  14: 174937,
}

/** Measured un-golfed shared DAG nodes of each Disp checker C_X (from core/*.disp). */
export const BT_SHARED_DAG: Record<number, number> = {
  0: 8740,
  1: 10610,
  2: 11654,
  3: 14584,
  4: 15666,
  5: 16031,
  6: 16227,
  7: 16525,
  9: 16757,
  10: 16948,
  11: 17057,
  12: 17173,
  13: 17293,
  14: 17413,
}

/** Verified exact-disp golfed bug-hunters M2_X in Tromp Binary Lambda Calculus bits. */
export const BLC_EXACT_M2: Record<number, number> = {
  0: 434962,
  1: 524878,
  2: 603703,
  3: 745405,
  4: 811681,
  5: 830836,
  6: 839959,
  7: 853579,
  9: 866146,
  10: 876502,
  11: 881545,
  12: 886906,
  13: 892396,
  14: 897940,
}

export interface CredenceColumnSpec {
  key: CredenceModelKey
  title: string
  sub: string
  L: number
  F: number
  max: number
  projected: boolean
  spec: (spineRank: number) => TierBoundSpec | null
}

function tmEnvelopeForRank(r: number): number[] {
  if (r <= 7) return [TM_BOUNDS.NF, TM_BOUNDS.ZF, TM_BOUNDS.nMahlo, TM_BOUNDS.I3]
  if (r <= 11) return [TM_BOUNDS.nMahlo, TM_BOUNDS.I3]
  return [TM_BOUNDS.I3]
}

const blcEquivProj = (r: number) => (r <= 7 ? 2370 : r <= 11 ? 2750 : 4470)
const btEquivProj = (r: number) => (r <= 7 ? 11654 : r <= 11 ? 16948 : 17413)

/** Returns the 3 horizon column models (TM, BLC, BT) for either exact M2_X or projected equiconsistent basis. */
export function getCredenceColumns(basis: BoundBasis): CredenceColumnSpec[] {
  const tmCol: CredenceColumnSpec = {
    key: 'tm',
    title: 'BB · Turing states',
    sub: 'Dec 2026: NF 159 · ZF 171 · I3 276',
    L: 6,
    F: 25,
    max: 450,
    projected: false,
    spec: r =>
      r >= 2
        ? { records: tmEnvelopeForRank(r).map(U => ({ U })), direct: TM_DIRECT[r] }
        : null,
  }

  if (basis === 'exact') {
    return [
      tmCol,
      {
        key: 'blc',
        title: 'BB_λ · BLC bits (M2_X)',
        sub: 'verified disp hunters (gold = 3.2k ref)',
        L: 37,
        F: 3213,
        max: 950000,
        projected: false,
        spec: r =>
          r >= 2 && BLC_EXACT_M2[r]
            ? {
                records: Object.keys(BLC_EXACT_M2)
                  .map(Number)
                  .filter(k => k >= r)
                  .map(k => ({ U: BLC_EXACT_M2[k]! })),
                refTick: 3213,
              }
            : null,
      },
      {
        key: 'bt',
        title: 'BT · Busy Tree (M2_X)',
        sub: 'verified unshared trees (223–566× golf)',
        L: 10,
        F: 420,
        max: 190000,
        projected: false,
        spec: r =>
          r >= 2 && BT_EXACT_M2[r]
            ? {
                records: Object.keys(BT_EXACT_M2)
                  .map(Number)
                  .filter(k => k >= r)
                  .map(k => ({ U: BT_EXACT_M2[k]! })),
              }
            : null,
      },
    ]
  }

  return [
    tmCol,
    {
      key: 'blc',
      title: 'BB_λ · equiconsist. (proj)',
      sub: 'λ-native rewrite (hatched = unverified)',
      L: 37,
      F: 206,
      max: 4500,
      projected: true,
      spec: r => (r >= 2 ? { records: [{ U: blcEquivProj(r) }] } : null),
    },
    {
      key: 'bt',
      title: 'BT · DAG floor (proj)',
      sub: 'shared DAG size (hatched = unverified)',
      L: 10,
      F: 42,
      max: 18000,
      projected: true,
      spec: r => (r >= 2 ? { records: [{ U: btEquivProj(r) }] } : null),
    },
  ]
}

export function fmtCompact(n: number): string {
  if (n >= 100000) return `${Math.round(n / 1000)}k`
  if (n >= 1000) return `${(n / 1000).toFixed(1)}k`
  return String(n)
}
