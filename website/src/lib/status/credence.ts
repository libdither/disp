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
// Verified bounds (2026-12-09):
//   - TM (`BB`): bbchallenge Logical_independence wiki (NF 159, ZF 171, NF+CS 181, ZFC+I3 276;
//     direct PA 184, Z2 245, Mahlo 352, Woodin 450; solved frontier L=6, Goldbach floor F=25)
//   - Native equiconsistent `BT` (strict pure tree-calculus △-nodes, verified on tc.py):
//     PA (FinSet) 3,148; Z2 (FinSet+IProp) 3,368; ZF 3,312; ZF+TG 3,804; ZF+Mahlo 4,151; ZF+Meas 4,216
//   - Native equiconsistent `BB_λ` (closed Tromp BLC bits, 689-716/716 checks each):
//     PA (ZF-Inf) 2,945; ZF 3,162 (51 bits under 3,213 ref); ZF+Univ 4,085; ZF+Mahlo 4,640; ZF+Meas 4,757
//   - Exact-Disp `M3_X` (bit-identical hash-consed C_X reconstruction, verified on tc.py):
//     46,349..88,814 △-nodes (~2x smaller than M2_X; M3_PURE BLC 127,191 bits)

export type CredenceModelKey = 'tm' | 'blc' | 'bt'
export type BoundBasis = 'native' | 'exact'

export interface BoundRecord {
  U: number
  k?: number
}

export interface TierBoundSpec {
  records: BoundRecord[]
  direct?: number
  refTick?: number
  /** True when this specific row falls back from native equiconsistent to exact-Disp M3/M2. */
  fallbackExact?: boolean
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

/** Verified standalone native pure tree-calculus (△-nodes) equiconsistent bug-hunters. */
export const BT_NATIVE = {
  PA: 3148, // FinSet (Ext + Adj + ∈-Ind, Kirby 2009 ≡ PA)
  Z2: 3368, // FinSet + impredicative classes (≡ Z2)
  ZF: 3312, // Zermelo-Fraenkel (641 shared DAG nodes)
  TG: 3804, // ZF + Grothendieck universes (+492)
  Mahlo: 4151, // ZF + Mahlo universes (+839)
  Meas: 4216, // ZF + Measurable universe (+904)
} as const

/** Verified standalone closed Tromp BLC (bits) equiconsistent bug-hunters. */
export const BLC_NATIVE = {
  PA: 2945, // ZF - Inf (≡ PA)
  ZF: 3162, // ZF (51 bits under ~3,213 1-Con(ZFC) reference)
  TG: 4085, // ZF + Universe (+923)
  Mahlo: 4640, // ZF + Mahlo (+1,478)
  Meas: 4757, // ZF + Measurable + Foundation (+1,595)
} as const

/** Verified exact-disp golfed bug-hunters M3_X (unshared △-nodes, ~2x smaller than M2_X). */
export const BT_EXACT_M3: Record<number, number> = {
  0: 46349,
  1: 55099,
  2: 60265,
  3: 73158,
  4: 78695,
  5: 80781,
  6: 81690,
  7: 83476,
  9: 84956,
  10: 86180,
  11: 86815,
  12: 87419,
  13: 88107,
  14: 88814,
}

/** Earlier verified exact-disp golfed bug-hunters M2_X (unshared △-nodes, retained for comparison). */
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

/** Verified exact-disp golfed bug-hunters in Tromp Binary Lambda Calculus bits (M3_PURE + M2_X). */
export const BLC_EXACT_M2: Record<number, number> = {
  0: 127191, // M3_PURE verified (down 3.42x from 434,962)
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

function btNativeSpec(r: number): TierBoundSpec | null {
  if (r < 2) return null
  if (r === 2) {
    return {
      records: [
        { U: BT_NATIVE.PA },
        { U: BT_NATIVE.ZF },
        { U: BT_NATIVE.TG },
        { U: BT_NATIVE.Mahlo },
        { U: BT_NATIVE.Meas },
      ],
    }
  }
  if (r <= 9) {
    return {
      records: [
        { U: BT_NATIVE.ZF },
        { U: BT_NATIVE.TG },
        { U: BT_NATIVE.Mahlo },
        { U: BT_NATIVE.Meas },
      ],
      direct: r === 7 ? BT_NATIVE.Z2 : undefined,
    }
  }
  if (r === 10) return { records: [{ U: BT_NATIVE.TG }, { U: BT_NATIVE.Mahlo }, { U: BT_NATIVE.Meas }] }
  if (r === 11) return { records: [{ U: BT_NATIVE.Mahlo }, { U: BT_NATIVE.Meas }] }
  if (r === 12) return { records: [{ U: BT_NATIVE.Meas }] }
  // Woodin / Vopěnka: no native standalone tree hunter yet -> honest fallback to verified exact-Disp M3_X
  const m3 = BT_EXACT_M3[r]
  return m3 ? { records: [{ U: m3 }], fallbackExact: true } : null
}

function blcNativeSpec(r: number): TierBoundSpec | null {
  if (r < 2) return null
  if (r === 2) {
    return {
      records: [
        { U: BLC_NATIVE.PA },
        { U: BLC_NATIVE.ZF },
        { U: BLC_NATIVE.TG },
        { U: BLC_NATIVE.Mahlo },
        { U: BLC_NATIVE.Meas },
      ],
      refTick: 3213,
    }
  }
  if (r <= 9) {
    return {
      records: [
        { U: BLC_NATIVE.ZF },
        { U: BLC_NATIVE.TG },
        { U: BLC_NATIVE.Mahlo },
        { U: BLC_NATIVE.Meas },
      ],
      refTick: 3213,
    }
  }
  if (r === 10) return { records: [{ U: BLC_NATIVE.TG }, { U: BLC_NATIVE.Mahlo }, { U: BLC_NATIVE.Meas }], refTick: 3213 }
  if (r === 11) return { records: [{ U: BLC_NATIVE.Mahlo }, { U: BLC_NATIVE.Meas }], refTick: 3213 }
  if (r === 12) return { records: [{ U: BLC_NATIVE.Meas }], refTick: 3213 }
  const m2 = BLC_EXACT_M2[r]
  return m2 ? { records: [{ U: m2 }], refTick: 3213, fallbackExact: true } : null
}

/**
 * Returns the 3 horizon column models (TM, BLC, BT):
 * - `'native'` (default): verified equiconsistent standalone hunters (TM Dec 2026, BT PA..Meas, BLC PA..Meas)
 *   with verified exact-Disp M3/M2 fallback for Woodin & Vopěnka.
 * - `'exact'`: verified bit-identical Disp checker C_X bug-hunters (M3_X in BT, M2_X in BLC).
 */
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

  if (basis === 'native') {
    return [
      tmCol,
      {
        key: 'blc',
        title: 'BB_λ · BLC bits (native verified)',
        sub: 'PA 2,945 · ZF 3,162 · Meas 4,757 (Woodin/VP: M2)',
        L: 37,
        F: 206,
        max: 950000,
        projected: false,
        spec: blcNativeSpec,
      },
      {
        key: 'bt',
        title: 'BT · Busy Tree (native verified)',
        sub: 'PA 3,148 · ZF 3,312 · Meas 4,216 (Woodin/VP: M3)',
        L: 10,
        F: 42,
        max: 110000,
        projected: false,
        spec: btNativeSpec,
      },
    ]
  }

  return [
    tmCol,
    {
      key: 'blc',
      title: 'BB_λ · Exact Disp C_X (M2/M3)',
      sub: 'bit-identical disp checkers (gold = 3.2k ref)',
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
      title: 'BT · Exact Disp C_X (M3_X)',
      sub: 'bit-identical disp checkers (2× smaller than M2)',
      L: 10,
      F: 420,
      max: 110000,
      projected: false,
      spec: r =>
        r >= 2 && BT_EXACT_M3[r]
          ? {
              records: Object.keys(BT_EXACT_M3)
                .map(Number)
                .filter(k => k >= r)
                .map(k => ({ U: BT_EXACT_M3[k]! })),
            }
          : null,
    },
  ]
}

export function fmtCompact(n: number): string {
  if (n >= 100000) return `${Math.round(n / 1000)}k`
  if (n >= 10000) return `${(n / 1000).toFixed(1)}k`
  if (n >= 1000) return `${(n / 1000).toFixed(2)}k`
  return String(n)
}

export interface CredencePeakStats {
  earlyMed: number
  golfMed: number
  golfMode: number
  /** Active highest-density region center where the tier's provers sit on the log axis. */
  peakVal: number
  /** Secondary hump peak (for drawing a subtle ghost marker showing the bimodal split). */
  secondaryVal: number
  /** 50% credible interval of the active hump. */
  hdrLo: number
  hdrHi: number
  /** Whether the early-cryptid hump currently dominates over the explicit golf ridge. */
  earlyDominant: boolean
}

/**
 * Computes the two hump peaks (early cryptid median vs Gamma(2) explicit-witness golf mode)
 * and active highest-density interval for placing provers directly onto the density landscape.
 */
export function credencePeakStats(opts: {
  model: CredenceModelKey
  L: number
  F: number
  records: BoundRecord[]
  w: number
  k?: number
}): CredencePeakStats {
  const { model, L, F, records, w, k = 0 } = opts
  const eOnly = tierCdf({ model, L, F, records, w: 1, k })
  const gOnly = tierCdf({ model, L, F, records, w: 0, k })
  const earlyMed = credenceQuantile(eOnly, 0.5)
  const golfMed = credenceQuantile(gOnly, 0.5)

  // Locate exact interior mode of the golf-limit density on the log-axis
  const N = 160
  const lo = Math.log(L)
  const hi = Math.log(Math.max(gOnly.Ustar, L + 1))
  let bestD = -1
  let golfMode = golfMed
  for (let i = 0; i < N; i++) {
    const a = Math.exp(lo + (i / N) * (hi - lo))
    const b = Math.exp(lo + ((i + 1) / N) * (hi - lo))
    const d = Math.max(0, gOnly.cdf(b) - gOnly.cdf(a))
    if (d > bestD) {
      bestD = d
      golfMode = Math.round(Math.sqrt(a * b))
    }
  }

  const earlyDominant = w > 0.55
  const peakVal = earlyDominant ? earlyMed : golfMode
  const secondaryVal = earlyDominant ? golfMode : earlyMed
  const activeCdf = earlyDominant ? eOnly : gOnly
  const hdrLo = credenceQuantile(activeCdf, 0.25)
  const hdrHi = credenceQuantile(activeCdf, 0.75)

  return { earlyMed, golfMed, golfMode, peakVal, secondaryVal, hdrLo, hdrHi, earlyDominant }
}

/** Returns crisp, readable log-axis tick values for the landscape horizon background. */
export function getLogAxisTicks(col: CredenceColumnSpec): number[] {
  if (col.key === 'tm') return [6, 10, 20, 40, 80, 159, 276, 450]
  if (col.key === 'blc') {
    return [37, 206, 1000, 3162, 20000, 100000, 900000]
  }
  return [10, 42, 200, 1000, 3312, 15000, 88814]
}
