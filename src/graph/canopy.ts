// Structured landmark catalog, typed relations, arrow definitions, and credence
// helpers for the /status Proof-Power Canopy & Busy Horizon visualizer.
//
// All verified upper bounds come directly from src/graph/credence.ts and
// website/src/lib/status/power-bounds.ts so numbers stay single-sourced.

import {
  BLC_NATIVE,
  BT_NATIVE,
  TM_BOUNDS,
  credenceQuantile,
  fmtCompact,
  tierCdf,
  type CredenceModelKey,
} from './credence'

export interface CanopyStratumSummary {
  id: string
  unlockShort: string
  blindShort: string
}

export interface RawGraphNode {
  id: string
  kind: string
  label: string
  sound?: boolean
}
export interface RawGraphEdge {
  kind: string
  src: string
  dst: string
  statusTag: string
  note?: string | null
}
export interface RawGraphSnapshot {
  nodes: RawGraphNode[]
  edges: RawGraphEdge[]
}

export type CanopyEdgeSource = 'graph' | 'hierarchy' | 'literature'

export type CanopyKind =
  | 'tier'
  | 'prover'
  | 'incomp'
  | 'code'
  | 'caught'
  | 'math'
  | 'open'
  | 'hunter'
  | 'loop'
  | 'refuted'

export type CanopyTierBand = 'core' | 'comp' | 'rel'

export type CanopyLayerKey = 'code' | 'provers' | 'incomp' | 'math' | 'hunters' | 'arrows'

export type CanopyEdgeKind =
  | 'proves_sound'
  | 'stronger'
  | 'equiv'
  | 'incomp'
  | 'certifies'
  | 'blocks'
  | 'refutes'

export interface TierBandMeta {
  band: CanopyTierBand
  shortLabel: string
  badge: string
  sourceFile: string
  summary: string
}

export const TIER_BANDS: Record<CanopyTierBand, TierBandMeta> = {
  core: {
    band: 'core',
    shortLabel: 'Live daily core',
    badge: 'Live core · kernel.disp',
    sourceFile: 'core/kernel.disp',
    summary:
      'Disp’s 4 runnable everyday checker layers in core/kernel.disp (concrete replay → loop-free types → tree recursion → W-tree kernel). Verified sound unconditionally in bare Lean 4 & Rocq 9 (0 extra axioms).',
  },
  comp: {
    band: 'comp',
    shortLabel: 'Verified extensions (0 axioms)',
    badge: 'Verified ext · 0 axioms',
    sourceFile: 'core/power_kernels.disp',
    summary:
      '4 stronger runnable checker layers in core/power_kernels.disp adding dynamic universes and impredicative propositions. Still proved unconditionally sound in bare Lean 4 & Rocq 9 with zero extra axioms.',
  },
  rel: {
    band: 'rel',
    shortLabel: 'Classical & large-cardinal tiers',
    badge: 'Relative axioms · model hyp.',
    sourceFile: 'core/power_kernels.disp',
    summary:
      '6 opt-in runnable layers in core/power_kernels.disp past the Gödel ceiling of bare Lean/Rocq. Proved relatively sound modulo explicit classical or large-cardinal set-theory models.',
  },
}

export interface ArrowTypeMeta {
  kind: CanopyEdgeKind
  symbol: string
  label: string
  shortLabel: string
  colorToken: 'teal' | 'ok' | 'blossom' | 'warn' | 'iris' | 'err'
  strokeStyle: 'solid-arrow' | 'double' | 'short-dash' | 'dot-arrow' | 'long-dash-arrow' | 'err-dash-arrow'
  desc: string
}

export const ARROW_TYPES: ArrowTypeMeta[] = [
  {
    kind: 'proves_sound',
    symbol: '⊢s',
    label: 'Proves sound',
    shortLabel: 'Proves sound',
    colorToken: 'teal',
    strokeStyle: 'solid-arrow',
    desc: 'Proves another checker only accepts true proofs (or settles its Gödel consistency hunter). By Gödel 2, a sound checker cannot prove itself sound—Disp’s W-tree Kernel is proved sound by Lean 4, Rocq 9, and Universe Factory.',
  },
  {
    kind: 'stronger',
    symbol: '→',
    label: 'Strictly stronger',
    shortLabel: 'Stronger',
    colorToken: 'ok',
    strokeStyle: 'solid-arrow',
    desc: 'Monotone stack inclusion (A ⊂ B): B accepts every proof A accepts, plus strictly more.',
  },
  {
    kind: 'equiv',
    symbol: '≃',
    label: 'Same proof strength',
    shortLabel: 'Same power',
    colorToken: 'teal',
    strokeStyle: 'double',
    desc: 'Equal halting and consistency strength—often completely independent software kernels or syntax.',
  },
  {
    kind: 'incomp',
    symbol: '∥',
    label: 'Incomparable',
    shortLabel: 'Incomparable',
    colorToken: 'blossom',
    strokeStyle: 'short-dash',
    desc: 'Neither checker contains the other: each decides or accepts things the other cannot (true poset branch).',
  },
  {
    kind: 'certifies',
    symbol: '⊢',
    label: 'Checks / settles',
    shortLabel: 'Checks',
    colorToken: 'warn',
    strokeStyle: 'dot-arrow',
    desc: 'Checker verifies a real Disp program, settles a classic math theorem, or proves a weaker bug-hunter loops forever.',
  },
  {
    kind: 'blocks',
    symbol: '⊬',
    label: 'Bug-hunter stumps',
    shortLabel: 'Stumps',
    colorToken: 'iris',
    strokeStyle: 'long-dash-arrow',
    desc: 'Adversarial program that loops forever iff the theory is consistent—so that checker can never prove it loops (hard Gödel cliff U*).',
  },
  {
    kind: 'refutes',
    symbol: '↯',
    label: 'Refutes / catches bug',
    shortLabel: 'Refutes',
    colorToken: 'err',
    strokeStyle: 'err-dash-arrow',
    desc: 'Concrete counterexample breaks an unsound checker (Ω refuting Accept-all), or checker catches a buggy Disp program.',
  },
]

export const ARROW_TYPE_BY_KIND: Record<CanopyEdgeKind, ArrowTypeMeta> = Object.fromEntries(
  ARROW_TYPES.map(a => [a.kind, a]),
) as Record<CanopyEdgeKind, ArrowTypeMeta>

export interface CanopyTierDef {
  id: string
  spineRank: number
  band: CanopyTierBand
  name: string
  subtitle: string
  raw: string
  tag: string
  imp: number
  tm: number | null
  bt: number | null
  blc: number | null
  lCol: string
  dCol: string
  workhorse?: boolean
  ceiling?: boolean
  desc: string
}

export interface CanopyNodeMeta {
  id: string
  name: string
  subtitle?: string
  raw?: string
  tag?: string
  kind: CanopyKind
  imp: number
  tier?: string
  x?: number
  desc: string
  /** Optional raw graph-data.json checker/node label for audit linkage. */
  graphLabel?: string
  /** Tier-specific fields when kind === 'tier'. */
  tierDef?: CanopyTierDef
  stratum?: CanopyStratumSummary
}

export interface CanopyEdge {
  from: string
  to: string
  kind: CanopyEdgeKind
  source?: CanopyEdgeSource
  note?: string
}

export interface NodeConnection {
  otherId: string
  otherName: string
  otherKind: CanopyKind
  edgeKind: CanopyEdgeKind
  direction: 'out' | 'in' | 'sym'
  badge: string
  source?: CanopyEdgeSource
  note?: string
}

export interface ModelConfig {
  key: CredenceModelKey
  shortLabel: string
  title: string
  unit: string
  L: number
  F: number
  minX: number
  maxX: number
}

export const MODEL_CONFIGS: Record<CredenceModelKey, ModelConfig> = {
  tm: {
    key: 'tm',
    shortLabel: 'TM · BB(n)',
    title: 'Turing machines · BB(n)',
    unit: 'states',
    L: 6,
    F: 25,
    minX: 1,
    maxX: 345,
  },
  bt: {
    key: 'bt',
    shortLabel: 'Tree · BT(n)',
    title: 'Native tree calculus · BT(n)',
    unit: '△-nodes',
    L: 10,
    F: 42,
    minX: 2,
    maxX: 130000,
  },
  blc: {
    key: 'blc',
    shortLabel: 'BLC · BB_λ',
    title: 'Binary lambda calculus · BB_λ(n)',
    unit: 'bits',
    L: 37,
    F: 206,
    minX: 8,
    maxX: 1200000,
  },
}

// ── 14 Real Disp Checker Tiers (all runnable handler stacks!) ────────────────
// Rungs 1–4: live daily core in core/kernel.disp (0 extra axioms)
// Rungs 5–8: unconditional computational extensions in core/power_kernels.disp (0 axioms)
// Rungs 9–14: classical & large-cardinal extensions in core/power_kernels.disp (relative)
export const CANOPY_TIERS: CanopyTierDef[] = [
  {
    id: 'H_PURE',
    spineRank: 0,
    band: 'core',
    name: 'Concrete Eval',
    subtitle: 'Ground trace replay (layer 1 of core/kernel.disp)',
    raw: 'H_PURE',
    tag: 'h_pure · trace',
    imp: 96,
    tm: null,
    bt: null,
    blc: null,
    lCol: '#58b368',
    dCol: '#86c98f',
    desc: 'Layer 1 of core/kernel.disp. Replays concrete finite evaluations (2 + 2 = 4, pairs, decidable equality) and rejects concrete counterexamples like buggy_dbl. Cannot quantify over arbitrary inputs.',
  },
  {
    id: 'H_BASE',
    spineRank: 1,
    band: 'core',
    name: 'Loop-free Types',
    subtitle: 'Dependent functions & universes without recursion (layer 2)',
    raw: 'H_BASE',
    tag: 'Π + Type_k',
    imp: 84,
    tm: null,
    bt: null,
    blc: null,
    lCol: '#45aa6a',
    dCol: '#7cc490',
    desc: 'Layer 2 of core/kernel.disp. Adds dependent functions (Π) and cumulative universes Type_0 : Type_1 : … with no recursion. Checks loop-free codecs like Nat↔U64 and Wasm.add_checked.',
  },
  {
    id: 'H_IND',
    spineRank: 2,
    band: 'core',
    name: 'Tree Recursion',
    subtitle: 'Guarded structural recursion over finite trees (layer 3 · PA)',
    raw: 'H_IND',
    tag: 'PA · ε₀',
    imp: 92,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.PA,
    blc: BLC_NATIVE.PA,
    lCol: '#2f9e6e',
    dCol: '#6ab992',
    desc: 'Layer 3 of core/kernel.disp. Adds guarded structural recursion over strict tree subterms—checking everyday Disp code (Nat.add, List.reverse, fast_dbl ≡ dbl, Ackermann). Equivalent in halting power to Peano Arithmetic (ε₀).',
  },
  {
    id: 'H_FULL',
    spineRank: 3,
    band: 'core',
    name: 'W-tree Kernel',
    subtitle: 'Disp’s live pinned checker (core/kernel.disp · check_module_eff)',
    raw: 'H_FULL',
    tag: 'kernel.disp · live',
    imp: 100,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#299678',
    dCol: '#63b49b',
    workhorse: true,
    desc: 'Disp’s live default checker (core/kernel.disp → check_module_eff). Adds infinitely-branching well-founded W-trees, verifying Disp’s stdlib, weaker checkers (Leaf-only, Stem-only, Tree Recursion / PA), Goodstein, and TREE(3). By Gödel 2, W-trees cannot prove their own kernel sound—Lean 4, Rocq 9 (0 axioms), and Universe Factory do.',
  },
  {
    id: 'H_SUPER',
    spineRank: 4,
    band: 'comp',
    name: 'Universe Factory',
    subtitle: 'Palmgren super-universe closure (core/power_kernels.disp)',
    raw: 'H_SUPER',
    tag: 'MLS (> Γ₀)',
    imp: 74,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#2e8f83',
    dCol: '#67aea3',
    desc: 'First extension in core/power_kernels.disp (0 extra axioms in Lean/Rocq). Adds SubUniv(A, B) to spin up fresh sub-universes dynamically—and is the first Disp tier strong enough to prove the live W-tree Kernel sound (settling its M3_FULL hunter).',
  },
  {
    id: 'H_MAHLO',
    spineRank: 5,
    band: 'comp',
    name: 'Predicative Mahlo',
    subtitle: 'Setzer predicative Mahlo fixed-point reflection (KPM)',
    raw: 'H_MAHLO',
    tag: 'KPM',
    imp: 56,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#248788',
    dCol: '#60b8b5',
    desc: 'Constructive Mahlo reflection in core/power_kernels.disp (0 extra axioms): reflects any universe-upgrading operator F down to a smaller closed sub-universe SubMahlo(F), proving Universe Factory consistent while staying constructive.',
  },
  {
    id: 'H_PI3',
    spineRank: 6,
    band: 'comp',
    name: 'Π₃ Reflection',
    subtitle: 'Rathjen constructive weakly-compact reflection (KP + Π₃)',
    raw: 'H_PI3',
    tag: 'KP + Π₃',
    imp: 50,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#1d7f8a',
    dCol: '#5fc8d8',
    desc: 'Top pure predicative proof-theory tier in core/power_kernels.disp (0 extra axioms): reflects ∀∃∀ universe properties downward and proves Predicative Mahlo consistent.',
  },
  {
    id: 'H_IMPRED',
    spineRank: 7,
    band: 'comp',
    name: 'Impredicative (Fω)',
    subtitle: 'Erased impredicative propositions (System Fω · Z₂)',
    raw: 'H_IMPRED',
    tag: 'IProp · Z₂',
    imp: 90,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#267896',
    dCol: '#6abce0',
    desc: 'Apex 0-axiom tier in core/power_kernels.disp. Adds erased impredicative propositions (IProp), certifying every polymorphic System Fω program and Friedman’s SCG(13)—verified unconditionally in bare Lean 4 and Rocq 9.',
  },
  {
    id: 'H_CLASSICAL',
    spineRank: 9,
    band: 'rel',
    name: 'Classical ZFC',
    subtitle: 'Excluded middle + ω set universes (Gödel ceiling of bare Lean/Rocq)',
    raw: 'H_CLASSICAL',
    tag: 'ZFC + {Iₙ}',
    imp: 99,
    tm: TM_BOUNDS.nMahlo,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#d99a2b',
    dCol: '#e6b555',
    ceiling: true,
    desc: 'Classical Gödel ceiling matching full Lean 4 and Rocq 9 (ZFC + ω universes). Past this dashed line, soundness in Lean/Rocq is relative to an explicit set-theory model assumption (here κ_ω).',
  },
  {
    id: 'H_TG',
    spineRank: 10,
    band: 'rel',
    name: 'Grothendieck Univs',
    subtitle: 'Tarski–Grothendieck unbounded universes (Mizar / Metamath)',
    raw: 'H_TG',
    tag: 'ZFC + TG',
    imp: 91,
    tm: TM_BOUNDS.nMahlo,
    bt: BT_NATIVE.TG,
    blc: BLC_NATIVE.TG,
    lCol: '#8872b8',
    dCol: '#a795e0',
    desc: 'Unbounded Grothendieck universes (GrothUniv(X)), matching Mizar and Metamath. Proves Classical ZFC consistent and settles the verified ZF bug-hunters (171 TM / 3,312 BT / 3,162 BLC).',
  },
  {
    id: 'H_LC_MAHLO',
    spineRank: 11,
    band: 'rel',
    name: 'Classical Mahlo',
    subtitle: 'Classical Mahlo cardinal (stationary inaccessible reflection)',
    raw: 'H_LC_MAHLO',
    tag: 'ZFC + Mahlo',
    imp: 68,
    tm: TM_BOUNDS.nMahlo,
    bt: BT_NATIVE.Mahlo,
    blc: BLC_NATIVE.Mahlo,
    lCol: '#7c5cbf',
    dCol: '#b79df0',
    desc: 'Classical large-cardinal counterpart to Predicative Mahlo: one universe closed under GrothUniv(X). Settles Friedman’s Mahlo-strength finite Boolean Relation Theory and proves Grothendieck Univs consistent.',
  },
  {
    id: 'H_MEAS',
    spineRank: 12,
    band: 'rel',
    name: 'Measurable',
    subtitle: 'Measurable cardinal (universe ultrafilter · 0#)',
    raw: 'H_MEAS',
    tag: 'ZFC + Meas',
    imp: 85,
    tm: TM_BOUNDS.I3,
    bt: BT_NATIVE.Meas,
    blc: BLC_NATIVE.Meas,
    lCol: '#7350b8',
    dCol: '#be9ef2',
    desc: 'Measurable cardinal (0#). Settles Analytic Determinacy, Friedman’s SRP, and Classical Mahlo bug-hunters (352 TM / 4,151 BT / 4,640 BLC). Incompatible with Gödel’s V = L.',
  },
  {
    id: 'H_WOODIN',
    spineRank: 13,
    band: 'rel',
    name: 'Woodin',
    subtitle: 'Woodin cardinal (Projective Determinacy)',
    raw: 'H_WOODIN',
    tag: 'ZFC + Woodin',
    imp: 69,
    tm: TM_BOUNDS.I3,
    bt: 88107,
    blc: 892396,
    lCol: '#6944ae',
    dCol: '#c6a2f5',
    desc: 'Woodin cardinal. Settles Projective Determinacy for infinite two-player games and proves Measurable bug-hunters (4,216 BT / 4,757 BLC) never halt.',
  },
  {
    id: 'H_VOPENKA',
    spineRank: 14,
    band: 'rel',
    name: 'Vopěnka',
    subtitle: 'Vopěnka’s Principle (universal class reflection)',
    raw: 'H_VOPENKA',
    tag: 'ZFC + VP',
    imp: 94,
    tm: TM_BOUNDS.I3,
    bt: 88814,
    blc: 897940,
    lCol: '#5e38a3',
    dCol: '#cfa9f8',
    desc: 'Vopěnka’s Principle: every proper class of structures has an elementary embedding. Top rung currently formalized in core/power_kernels.disp (still strictly below rank-into-rank I3 and Laver tables).',
  },
]

// ── Sibling Proof Assistants (Left Wing) ─────────────────────────────────────
export interface ProverDef {
  id: string
  name: string
  tier: string
  imp: number
  angA: number
  angB: number
  rOff: number
  graphLabel?: string
  desc: string
}

export const CANOPY_PROVERS: ProverDef[] = [
  {
    id: 'Twelf',
    name: 'Twelf / LF',
    tier: 'H_BASE',
    imp: 44,
    angA: -120,
    angB: -116,
    rOff: 0,
    desc: 'Logical Framework (LF): loop-free dependent type theory used for representing syntax and deductive rules.',
  },
  {
    id: 'ACL2',
    name: 'ACL2 / SPARK',
    tier: 'H_IND',
    imp: 64,
    angA: -124,
    angB: -120,
    rOff: -8,
    desc: 'Industrial first-order induction up to ε₀ (Peano Arithmetic strength) used in hardware and avionics verification.',
  },
  {
    id: 'Idris2',
    name: 'Idris 2',
    tier: 'H_FULL',
    imp: 56,
    angA: -138,
    angB: -128,
    rOff: -6,
    desc: 'Predicative dependent types with structural totality checking (roughly W-tree Kernel strength).',
  },
  {
    id: 'Agda',
    name: 'Agda',
    tier: 'H_SUPER',
    imp: 84,
    angA: -127,
    angB: -122,
    rOff: 0,
    desc: 'Predicative Martin-Löf type theory with universes and induction-recursion—sits beside Disp’s W-tree Kernel / Universe Factory tiers.',
  },
  {
    id: 'HOLLight',
    name: 'HOL Light',
    tier: 'H_IMPRED',
    imp: 46,
    angA: -146,
    angB: -138,
    rOff: 2,
    desc: 'Minimal classical Higher-Order Logic kernel (bounded Zermelo strength—stronger than Z₂/Fω, strictly below full ZFC replacement).',
  },
  {
    id: 'Isabelle',
    name: 'Isabelle/HOL',
    tier: 'H_IMPRED',
    imp: 72,
    angA: -135,
    angB: -125,
    rOff: 6,
    desc: 'Classical Higher-Order Logic with type classes (Zermelo strength; sits between Impredicative Fω and full Classical ZFC).',
  },
  {
    id: 'Lean4',
    name: 'Lean 4',
    tier: 'H_CLASSICAL',
    imp: 97,
    angA: -129,
    angB: -121,
    rOff: 0,
    graphLabel: 'Lean 4',
    desc: 'Independent external trust root (ZFC + {Iₙ}). Proves Disp’s live W-tree Kernel (core/lean/Spec.lean:check_eff_sound) and rungs 5–8 (ExtProofs.lean) sound with zero extra axioms.',
  },
  {
    id: 'Rocq9',
    name: 'Rocq 9',
    tier: 'H_CLASSICAL',
    imp: 95,
    angA: -144,
    angB: -137,
    rOff: 0,
    graphLabel: 'Rocq 9',
    desc: 'Second independent external trust root (Coq / Rocq 9, ZFC + {Iₙ}). Independently proves Disp’s live W-tree Kernel (core/rocq/Spec.v:check_eff_sound) and rungs 5–8 sound with zero extra axioms.',
  },
  {
    id: 'Mizar',
    name: 'Mizar',
    tier: 'H_TG',
    imp: 80,
    angA: -118,
    angB: -119,
    rOff: 2,
    desc: 'Proof assistant built directly on Tarski–Grothendieck set theory—same logical shell as Disp’s Grothendieck Univs tier.',
  },
  {
    id: 'Metamath',
    name: 'Metamath (TG)',
    tier: 'H_TG',
    imp: 50,
    angA: -134,
    angB: -133,
    rOff: 2,
    desc: 'Tiny substitution verifier whose main set.mm library includes Tarski–Grothendieck universes.',
  },
]

// ── Incomparable Branches (Low AND High Poset Structure) ─────────────────────
export interface IncompDef {
  id: string
  name: string
  raw: string
  imp: number
  pair: string
  tier: string
  angA: number
  angB: number
  rFracA: number | null
  rIdxB: number
  graphLabel?: string
  desc: string
}

export const CANOPY_INCOMPS: IncompDef[] = [
  {
    id: 'C_leaf',
    name: 'Leaf-only',
    raw: 'C_leaf',
    imp: 67,
    pair: 'C_stem',
    tier: 'H_PURE',
    angA: -149,
    angB: -149,
    rFracA: 0.9,
    rIdxB: 1.8,
    graphLabel: 'C_leaf',
    desc: 'Audit micro-checker in Disp that accepts only leaf-shaped tree terms. Proved sound by W-tree Kernel (C_leaf_sound), and strictly incomparable with Stem-only.',
  },
  {
    id: 'C_stem',
    name: 'Stem-only',
    raw: 'C_stem',
    imp: 67,
    pair: 'C_leaf',
    tier: 'H_BASE',
    angA: -134,
    angB: -135,
    rFracA: 1.08,
    rIdxB: 2.7,
    graphLabel: 'C_stem',
    desc: 'Audit micro-checker in Disp that accepts only stem-shaped tree terms. Proved sound by W-tree Kernel (C_stem_sound), and strictly incomparable with Leaf-only.',
  },
  {
    id: 'HoTT',
    name: 'HoTT / Univalence',
    raw: 'HoTT',
    imp: 66,
    pair: 'H_CLASSICAL',
    tier: 'H_IMPRED',
    angA: -114,
    angB: -111,
    rFracA: null,
    rIdxB: 7.4,
    desc: 'Constructive Homotopy Type Theory: the Univalence axiom conflicts with uniqueness of identity proofs (Axiom K), making it axiom-incomparable with classical UIP systems.',
  },
  {
    id: 'VeqL',
    name: 'ZF + V=L',
    raw: 'V=L',
    imp: 63,
    pair: 'H_MEAS',
    tier: 'H_MEAS',
    angA: -124,
    angB: -126,
    rFracA: null,
    rIdxB: 11.2,
    desc: 'Gödel’s Axiom of Constructibility (V = L). By Scott’s theorem, V = L is provably incompatible with a measurable cardinal—a concrete high-altitude incomparable branch.',
  },
]

// ── Real Disp Programs Checked (or Caught) by the Live Kernel ────────────────
// Note: these are concrete PROGRAMS checked by Disp's live kernel (squares),
// distinct from the 14 checker rungs themselves (circles/rings).
export interface CodeLandmarkDef {
  id: string
  name: string
  subtitle: string
  raw: string
  tier: string
  imp: number
  xTm: number
  xBt: number
  xBlc: number
  angA: number
  angB: number
  kind: 'code' | 'caught'
  graphLabel?: string
  desc: string
}

export const CANOPY_DISP_CODE: CodeLandmarkDef[] = [
  {
    id: 'D_TWO',
    name: '2 + 2 = 4',
    subtitle: 'Ground arithmetic trace (checked by Concrete Eval)',
    raw: 'ground',
    tier: 'H_PURE',
    imp: 56,
    xTm: 1.8,
    xBt: 3.5,
    xBlc: 12,
    angA: -62,
    angB: -70,
    kind: 'code',
    desc: 'Zero-search concrete evaluation trace right next to the origin—not a checker tier, just a concrete program settled by Concrete Eval.',
  },
  {
    id: 'D_CODEC',
    name: 'Wasm.add · Nat↔U64',
    subtitle: 'Verified Wasm addition & integer codec (lib/wasm/proofs.disp)',
    raw: 'Wasm.add_checked',
    tier: 'H_BASE',
    imp: 72,
    xTm: 3.8,
    xBt: 7.5,
    xBlc: 26,
    angA: -112,
    angB: -108,
    kind: 'code',
    graphLabel: 'Wasm.add_checked',
    desc: 'Real Disp refinement proof in lib/wasm/proofs.disp verifying Wasm.add_checked against Nat.add (plus integer codec Nat↔U64). Sits near the center because it is an ordinary program well inside Disp’s live checker.',
  },
  {
    id: 'D_NAT',
    name: 'Nat.add · List.rev',
    subtitle: 'Verified Disp stdlib functions (lib/nat.disp, lib/list.disp)',
    raw: 'Nat.add',
    tier: 'H_IND',
    imp: 85,
    xTm: 10,
    xBt: 32,
    xBlc: 105,
    angA: -76,
    angB: -71,
    kind: 'code',
    graphLabel: 'Nat.add',
    desc: 'Real verified Disp standard-library functions (lib/nat.disp, lib/list.disp). Needs Tree Recursion (layer 3) and is checked live by Disp’s W-tree Kernel in the trust graph.',
  },
  {
    id: 'D_FAST',
    name: 'fast_dbl ≡ dbl',
    subtitle: 'Verified optimization equivalence proof (pf_fast_dbl)',
    raw: 'fast_dbl',
    tier: 'H_IND',
    imp: 52,
    xTm: 8,
    xBt: 22,
    xBlc: 78,
    angA: -83,
    angB: -79,
    kind: 'code',
    graphLabel: 'fast_dbl',
    desc: 'Real behavioral refinement proof in Disp’s trust audit certifying that fast_dbl matches spec dbl for every input.',
  },
  {
    id: 'D_BUGGY',
    name: 'buggy_dbl (rejected)',
    subtitle: 'Faulty optimization caught on counterexample #0',
    raw: 'buggy_dbl',
    tier: 'H_PURE',
    imp: 62,
    xTm: 3.0,
    xBt: 5.5,
    xBlc: 19,
    angA: -41,
    angB: -37,
    kind: 'caught',
    graphLabel: 'buggy_dbl',
    desc: 'Deliberately buggy implementation in Disp’s trust audit—rejected immediately on concrete counterexample #0.',
  },
  {
    id: 'D_SABO',
    name: 'ext:sabotaged (caught)',
    subtitle: 'Sabotaged evaluator caught by differential testing',
    raw: 'ext:sabotaged',
    tier: 'H_PURE',
    imp: 44,
    xTm: 2.3,
    xBt: 4.2,
    xBlc: 15,
    angA: -31,
    angB: -29,
    kind: 'caught',
    graphLabel: 'ext:sabotaged',
    desc: 'Sabotaged evaluator in Disp’s trust audit—caught on output mismatch #2 against reference disp:Machine.',
  },
]

// ── Model-Specific Verified Bug-Hunters & Math Landmarks ─────────────────────
export interface HunterDef {
  id: string
  name: string
  raw?: string
  imp: number
  x: number
  angA: number
  blocks: string
  alsoBlocks?: string[]
  solvedBy?: string
  desc: string
}

export interface MathLandmarkDef {
  id: string
  name: string
  tier: string
  imp: number
  x: number
  angA: number
  angB: number
  open: boolean
  desc: string
}

export const MODEL_LANDMARKS: Record<
  CredenceModelKey,
  { hunters: HunterDef[]; math: MathLandmarkDef[] }
> = {
  tm: {
    hunters: [
      {
        id: 'M_NF',
        name: 'NF (159)',
        imp: 87,
        x: 159,
        angA: -59,
        blocks: 'H_IMPRED',
        alsoBlocks: ['H_IND', 'H_FULL'],
        desc: 'Verified 159-state New Foundations bug-hunter (bbchallenge Dec 2026). Gives the tightest TM envelope for Tree Recursion through Impredicative (Fω).',
      },
      {
        id: 'M_ZF',
        name: 'ZF (171)',
        imp: 96,
        x: 171,
        angA: -45,
        blocks: 'H_CLASSICAL',
        alsoBlocks: ['Lean4', 'Rocq9'],
        solvedBy: 'H_TG',
        desc: 'Verified 171-state ZF bug-hunter (bbchallenge Dec 2026). Loops forever iff ZF is consistent; Grothendieck Univs settles it.',
      },
      {
        id: 'M_NFCS',
        name: 'NF+CS (181)',
        imp: 77,
        x: 181,
        angA: -35,
        blocks: 'H_LC_MAHLO',
        alsoBlocks: ['H_CLASSICAL', 'H_TG'],
        desc: 'Verified 181-state n-Mahlo-strength bug-hunter—current TM envelope cliff for Classical ZFC through Classical Mahlo.',
      },
      {
        id: 'M_PA',
        name: 'PA direct (184)',
        imp: 47,
        x: 184,
        angA: -66,
        blocks: 'H_IND',
        solvedBy: 'H_FULL',
        desc: 'Direct 184-state Peano Arithmetic bug-hunter. Disp’s W-tree Kernel proves it loops forever.',
      },
      {
        id: 'M_Z2',
        name: 'Z₂ direct (245)',
        imp: 43,
        x: 245,
        angA: -56,
        blocks: 'H_IMPRED',
        desc: 'Direct 245-state second-order arithmetic (Z₂) bug-hunter.',
      },
      {
        id: 'M_I3',
        name: 'ZFC+I3 (276)',
        imp: 86,
        x: 276,
        angA: -47,
        blocks: 'H_VOPENKA',
        alsoBlocks: ['H_MEAS', 'H_WOODIN'],
        desc: 'Verified 276-state rank-into-rank I3 machine (Dec 2026)—sits past even Vopěnka’s Principle.',
      },
      {
        id: 'M_MAH',
        name: 'Mahlo (352)',
        imp: 45,
        x: 335,
        angA: -39,
        blocks: 'H_LC_MAHLO',
        solvedBy: 'H_MEAS',
        desc: 'Direct 352-state ZFC+Mahlo bug-hunter (plotted at the outer rim). Measurable proves it never halts.',
      },
    ],
    math: [
      {
        id: 'P_BB5',
        name: 'BB(5)=47M',
        tier: 'H_PURE',
        imp: 92,
        x: 5,
        angA: -53,
        angB: -56,
        open: false,
        desc: 'Proved 5-state Busy Beaver champion: halts after 47,176,870 steps (verified July 2024).',
      },
      {
        id: 'P_ANTI',
        name: 'Antihydra (6?)',
        tier: 'H_IND',
        imp: 86,
        x: 6,
        angA: -61,
        angB: -54,
        open: true,
        desc: 'Open 6-state Collatz-like BB(6) cryptid sitting right on the solved frontier L = 6.',
      },
      {
        id: 'P_ACK',
        name: 'Ackermann',
        tier: 'H_IND',
        imp: 77,
        x: 12,
        angA: -56,
        angB: -62,
        open: false,
        desc: 'Outgrows first-order primitive recursion, but higher-order structural recursion in Tree Recursion (ε₀) certifies it.',
      },
      {
        id: 'P_COLL',
        name: 'Collatz (?)',
        tier: 'H_IND',
        imp: 70,
        x: 15,
        angA: -46,
        angB: -46,
        open: true,
        desc: 'The 3n + 1 conjecture (conceptual placement)—still open whether PA or ZFC decides it.',
      },
      {
        id: 'P_GOOD',
        name: 'Goodstein',
        tier: 'H_FULL',
        imp: 64,
        x: 19,
        angA: -69,
        angB: -58,
        open: false,
        desc: 'Kirby–Paris Goodstein sequence: unprovable in Peano Arithmetic, settled by W-tree Kernel.',
      },
      {
        id: 'P_HYD',
        name: 'Hydra game',
        tier: 'H_FULL',
        imp: 52,
        x: 21,
        angA: -73,
        angB: -63,
        open: false,
        desc: 'Kirby–Paris regenerating-head Hydra game: unprovable in PA, settled by W-tree Kernel.',
      },
      {
        id: 'P_PH',
        name: 'Paris–Harrington',
        tier: 'H_FULL',
        imp: 46,
        x: 17,
        angA: -51,
        angB: -51,
        open: false,
        desc: 'First natural finite Ramsey theorem shown independent of Peano Arithmetic.',
      },
      {
        id: 'P_TREE',
        name: 'TREE(3)',
        tier: 'H_FULL',
        imp: 90,
        x: 24,
        angA: -63,
        angB: -53,
        open: false,
        desc: 'Kruskal labeled-tree theorem—needs transfinite induction past ε₀, settled by Disp’s W-tree Kernel.',
      },
      {
        id: 'P_GOLD',
        name: 'Goldbach (25?)',
        tier: 'H_IND',
        imp: 85,
        x: 25,
        angA: -51,
        angB: -47,
        open: true,
        desc: '25-state Turing machine halting iff Goldbach’s conjecture is false (also our soft golf floor F = 25).',
      },
      {
        id: 'P_FOM',
        name: 'System Fω',
        tier: 'H_IMPRED',
        imp: 84,
        x: 46,
        angA: -61,
        angB: -57,
        open: false,
        desc: 'Strong normalization for polymorphic λ-calculus—unlocked by Impredicative (Fω).',
      },
      {
        id: 'P_SCG',
        name: 'Friedman SCG(13)',
        tier: 'H_IMPRED',
        imp: 50,
        x: 56,
        angA: -54,
        angB: -51,
        open: false,
        desc: 'Subcubic graph game requiring second-order arithmetic (Z₂ / Impredicative Fω).',
      },
      {
        id: 'P_RH',
        name: 'Riemann Hyp.(?)',
        tier: 'H_CLASSICAL',
        imp: 60,
        x: 74,
        angA: -48,
        angB: -48,
        open: true,
        desc: 'Open Π₁ conjecture (conceptual placement; the verified Yedidia–Aaronson Riemann TM is 5,372 states).',
      },
      {
        id: 'P_BRT',
        name: 'Finite BRT',
        tier: 'H_LC_MAHLO',
        imp: 54,
        x: 86,
        angA: -57,
        angB: -55,
        open: false,
        desc: 'Harvey Friedman’s Mahlo-strength finite Boolean Relation Theory.',
      },
      {
        id: 'P_AD',
        name: 'Analytic Det.',
        tier: 'H_MEAS',
        imp: 74,
        x: 105,
        angA: -64,
        angB: -56,
        open: false,
        desc: 'Martin’s Analytic Determinacy—equivalent in strength to a measurable cardinal / 0#.',
      },
      {
        id: 'P_SRP',
        name: 'Friedman SRP',
        tier: 'H_MEAS',
        imp: 48,
        x: 118,
        angA: -53,
        angB: -49,
        open: false,
        desc: 'Friedman’s Stationary Ramsey Property (7,910-state YA16 TM)—settled at Measurable.',
      },
      {
        id: 'P_PD',
        name: 'Projective Det.',
        tier: 'H_WOODIN',
        imp: 68,
        x: 132,
        angA: -62,
        angB: -55,
        open: false,
        desc: 'Every projective infinite two-player game has a winning strategy (Woodin cardinal level).',
      },
      {
        id: 'P_LAVER',
        name: 'Laver / I3',
        tier: 'H_VOPENKA',
        imp: 82,
        x: 315,
        angA: -60,
        angB: -55,
        open: true,
        desc: 'Rank-into-rank I3 embeddings and Laver table period growth—strictly beyond Disp’s Vopěnka canopy.',
      },
    ],
  },
  bt: {
    hunters: [
      {
        id: 'M_PA',
        name: 'PA (3.15k)',
        imp: 88,
        x: BT_NATIVE.PA,
        angA: -61,
        blocks: 'H_IND',
        solvedBy: 'H_FULL',
        desc: 'Verified native strict tree-calculus PA bug-hunter (3,148 △-nodes, FinSet ≡ PA). W-tree Kernel settles it.',
      },
      {
        id: 'M_ZF',
        name: 'ZF (3.31k)',
        imp: 96,
        x: BT_NATIVE.ZF,
        angA: -51,
        blocks: 'H_CLASSICAL',
        alsoBlocks: ['Lean4', 'Rocq9'],
        solvedBy: 'H_TG',
        desc: 'Verified native strict tree-calculus ZF bug-hunter (3,312 △-nodes, 641 DAG). Grothendieck Univs settles it.',
      },
      {
        id: 'M_Z2',
        name: 'Z₂ (3.37k)',
        imp: 46,
        x: BT_NATIVE.Z2,
        angA: -44,
        blocks: 'H_IMPRED',
        desc: 'Verified native strict tree-calculus Z₂ bug-hunter (3,368 △-nodes).',
      },
      {
        id: 'M_TG',
        name: 'TG (3.80k)',
        imp: 78,
        x: BT_NATIVE.TG,
        angA: -39,
        blocks: 'H_TG',
        solvedBy: 'H_LC_MAHLO',
        desc: 'Verified native strict tree-calculus ZF+TG bug-hunter (3,804 △-nodes).',
      },
      {
        id: 'M_MAH',
        name: 'Mahlo (4.15k)',
        imp: 55,
        x: BT_NATIVE.Mahlo,
        angA: -33,
        blocks: 'H_LC_MAHLO',
        solvedBy: 'H_MEAS',
        desc: 'Verified native strict tree-calculus ZF+Mahlo bug-hunter (4,151 △-nodes).',
      },
      {
        id: 'M_MEAS',
        name: 'Meas (4.22k)',
        imp: 85,
        x: BT_NATIVE.Meas,
        angA: -28,
        blocks: 'H_MEAS',
        solvedBy: 'H_WOODIN',
        desc: 'Verified native strict tree-calculus ZF+Meas bug-hunter (4,216 △-nodes).',
      },
      {
        id: 'M_FULL',
        name: 'W-tree hunter (73k)',
        raw: 'M3_FULL',
        imp: 74,
        x: 73158,
        angA: -59,
        blocks: 'H_FULL',
        solvedBy: 'H_SUPER',
        desc: 'Bit-identical exact-Disp W-tree Kernel bug-hunter M3_FULL (73,158 △-nodes, 14,584 shared DAG). W-tree Kernel cannot settle it (Gödel 2); Universe Factory proves it loops.',
      },
      {
        id: 'M_VP',
        name: 'Vopěnka hunter (89k)',
        raw: 'M3_VOPENKA',
        imp: 86,
        x: 88814,
        angA: -46,
        blocks: 'H_VOPENKA',
        desc: 'Bit-identical exact-Disp Vopěnka bug-hunter M3_VOPENKA (88,814 △-nodes, 17,413 DAG).',
      },
    ],
    math: [
      { id: 'P_BB5', name: 'Tree(10) frontier', tier: 'H_PURE', imp: 80, x: 6, angA: -53, angB: -56, open: false, desc: 'Concrete tree-calculus trace inside the solved frontier L = 10 △-nodes.' },
      { id: 'P_ACK', name: 'Ackermann', tier: 'H_IND', imp: 76, x: 52, angA: -56, angB: -62, open: false, desc: 'Certified by Tree Recursion (PA / System T).' },
      { id: 'P_GOOD', name: 'Goodstein', tier: 'H_FULL', imp: 64, x: 110, angA: -66, angB: -58, open: false, desc: 'Settled by W-tree Kernel.' },
      { id: 'P_TREE', name: 'TREE(3)', tier: 'H_FULL', imp: 90, x: 185, angA: -58, angB: -53, open: false, desc: 'Settled by W-tree Kernel.' },
      { id: 'P_FOM', name: 'System Fω', tier: 'H_IMPRED', imp: 84, x: 520, angA: -59, angB: -57, open: false, desc: 'Unlocked by Impredicative (Fω).' },
      { id: 'P_BRT', name: 'Finite BRT', tier: 'H_LC_MAHLO', imp: 54, x: 1050, angA: -54, angB: -55, open: false, desc: 'Settled at Classical Mahlo.' },
      { id: 'P_AD', name: 'Analytic Det.', tier: 'H_MEAS', imp: 74, x: 1750, angA: -63, angB: -56, open: false, desc: 'Settled at Measurable.' },
      { id: 'P_PD', name: 'Projective Det.', tier: 'H_WOODIN', imp: 68, x: 12000, angA: -55, angB: -55, open: false, desc: 'Settled at Woodin.' },
      { id: 'P_LAVER', name: 'Laver / I3', tier: 'H_VOPENKA', imp: 82, x: 115000, angA: -58, angB: -55, open: true, desc: 'Rank-into-rank territory strictly beyond Disp’s Vopěnka canopy.' },
    ],
  },
  blc: {
    hunters: [
      { id: 'M_PA', name: 'PA (2.95k b)', imp: 88, x: BLC_NATIVE.PA, angA: -61, blocks: 'H_IND', solvedBy: 'H_FULL', desc: 'Verified closed Tromp BLC PA bug-hunter (2,945 bits, 690/690 checks). W-tree Kernel settles it.' },
      { id: 'M_ZF', name: 'ZF (3.16k b)', imp: 96, x: BLC_NATIVE.ZF, angA: -50, blocks: 'H_CLASSICAL', alsoBlocks: ['Lean4', 'Rocq9'], solvedBy: 'H_TG', desc: 'Verified closed Tromp BLC ZF bug-hunter (3,162 bits—51 bits under the ~3,213-bit reference).' },
      { id: 'M_TG', name: 'TG (4.09k b)', imp: 78, x: BLC_NATIVE.TG, angA: -41, blocks: 'H_TG', solvedBy: 'H_LC_MAHLO', desc: 'Verified closed BLC ZF+Univ hunter (4,085 bits, 703/703 checks).' },
      { id: 'M_MAH', name: 'Mahlo (4.64k)', imp: 55, x: BLC_NATIVE.Mahlo, angA: -34, blocks: 'H_LC_MAHLO', solvedBy: 'H_MEAS', desc: 'Verified closed BLC ZF+Mahlo hunter (4,640 bits, 703/703 checks).' },
      { id: 'M_MEAS', name: 'Meas (4.76k b)', imp: 85, x: BLC_NATIVE.Meas, angA: -28, blocks: 'H_MEAS', solvedBy: 'H_WOODIN', desc: 'Verified closed BLC ZF+Meas hunter (4,757 bits, 716/716 checks).' },
      { id: 'M_VP', name: 'Vopěnka hunter (898k)', raw: 'M2_VOPENKA', imp: 86, x: 897940, angA: -47, blocks: 'H_VOPENKA', desc: 'Exact-Disp Vopěnka closed BLC hunter M2_VOPENKA (897,940 bits).' },
    ],
    math: [
      { id: 'P_BB5', name: 'BLC(36)', tier: 'H_PURE', imp: 82, x: 34, angA: -53, angB: -56, open: false, desc: 'Solved small Binary Lambda Calculus frontier (L = 37 bits).' },
      { id: 'P_ACK', name: 'Ackermann', tier: 'H_IND', imp: 76, x: 160, angA: -56, angB: -62, open: false, desc: 'Certified by Tree Recursion.' },
      { id: 'P_TREE', name: 'TREE(3)', tier: 'H_FULL', imp: 90, x: 420, angA: -60, angB: -53, open: false, desc: 'Settled by W-tree Kernel.' },
      { id: 'P_FOM', name: 'System Fω', tier: 'H_IMPRED', imp: 84, x: 1150, angA: -58, angB: -57, open: false, desc: 'Unlocked by Impredicative (Fω).' },
      { id: 'P_AD', name: 'Analytic Det.', tier: 'H_MEAS', imp: 74, x: 2400, angA: -62, angB: -56, open: false, desc: 'Settled at Measurable.' },
      { id: 'P_PD', name: 'Projective Det.', tier: 'H_WOODIN', imp: 68, x: 45000, angA: -55, angB: -55, open: false, desc: 'Settled at Woodin.' },
      { id: 'P_LAVER', name: 'Laver / I3', tier: 'H_VOPENKA', imp: 82, x: 1080000, angA: -58, angB: -55, open: true, desc: 'Beyond Disp’s Vopěnka canopy.' },
    ],
  },
}

export interface RefutedDef {
  id: string
  name: string
  raw: string
  imp: number
  angA: number
  angB: number
  rFrac: number
  graphLabel: string
  desc: string
}

export const CANOPY_REFUTED: RefutedDef[] = [
  {
    id: 'C_any',
    name: 'Accept-all (refuted)',
    raw: 'C_any',
    imp: 93,
    angA: -19,
    angB: -12,
    rFrac: 0.77,
    graphLabel: 'C_any',
    desc: 'Unsound toy checker claiming every term halts—immediately refuted in Disp’s audit by the looping term Ω = (λx.xx)(λx.xx).',
  },
  {
    id: 'C_bad_ind',
    name: 'Unchecked-fix (refuted)',
    raw: 'C_bad_ind',
    imp: 71,
    angA: -30,
    angB: -21,
    rFrac: 0.62,
    graphLabel: 'C_bad_ind',
    desc: 'Unsound toy checker accepting non-decreasing recursion (fix f = f(fix f))—second concrete refuted checker in Disp’s audit.',
  },
]

export const QUICK_JUMP_IDS = [
  'H_FULL',
  'D_NAT',
  'Lean4',
  'H_CLASSICAL',
  'M_ZF',
  'P_TREE',
  'VeqL',
  'C_any',
] as const

/** Build complete landmark metadata map for a given computation model. */
export function buildCanopyCatalog(
  model: CredenceModelKey,
  strata: readonly CanopyStratumSummary[] = [],
): Map<string, CanopyNodeMeta> {
  const stratumById = new Map(strata.map(s => [s.id, s]))
  const m = new Map<string, CanopyNodeMeta>()
  for (const t of CANOPY_TIERS) {
    m.set(t.id, {
      id: t.id,
      name: t.name,
      subtitle: t.subtitle,
      raw: t.raw,
      tag: t.tag,
      kind: 'tier',
      imp: t.imp,
      desc: t.desc,
      graphLabel: t.raw,
      tierDef: t,
      stratum: stratumById.get(t.id),
    })
  }
  for (const p of CANOPY_PROVERS) {
    m.set(p.id, {
      id: p.id,
      name: p.name,
      kind: 'prover',
      imp: p.imp,
      tier: p.tier,
      desc: p.desc,
      graphLabel: p.graphLabel,
    })
  }
  for (const inc of CANOPY_INCOMPS) {
    m.set(inc.id, {
      id: inc.id,
      name: inc.name,
      raw: inc.raw,
      kind: 'incomp',
      imp: inc.imp,
      tier: inc.tier,
      desc: inc.desc,
      graphLabel: inc.graphLabel,
    })
  }
  for (const c of CANOPY_DISP_CODE) {
    m.set(c.id, {
      id: c.id,
      name: c.name,
      subtitle: c.subtitle,
      raw: c.raw,
      kind: c.kind,
      imp: c.imp,
      tier: c.tier,
      x: model === 'tm' ? c.xTm : model === 'bt' ? c.xBt : c.xBlc,
      desc: c.desc,
      graphLabel: c.graphLabel,
    })
  }
  const ml = MODEL_LANDMARKS[model]
  for (const p of ml.math) {
    m.set(p.id, {
      id: p.id,
      name: p.name,
      kind: p.open ? 'open' : 'math',
      imp: p.imp,
      tier: p.tier,
      x: p.x,
      desc: p.desc,
    })
  }
  for (const h of ml.hunters) {
    m.set(h.id, {
      id: h.id,
      name: h.name,
      raw: h.raw,
      kind: 'hunter',
      imp: h.imp,
      x: h.x,
      desc: h.desc,
    })
  }
  m.set('P_OMEGA', {
    id: 'P_OMEGA',
    name: 'Ω (loop)',
    raw: 'Ω',
    kind: 'loop',
    imp: 81,
    desc: 'Minimal non-halting loop (λx.xx)(λx.xx)—concrete counterexample that refutes unsound checkers.',
  })
  for (const rf of CANOPY_REFUTED) {
    m.set(rf.id, {
      id: rf.id,
      name: rf.name,
      raw: rf.raw,
      kind: 'refuted',
      imp: rf.imp,
      desc: rf.desc,
      graphLabel: rf.graphLabel,
    })
  }
  return m
}

// ── Direct graph-data.json Linkage & Edge Derivation ─────────────────────────
export const GRAPH_LABEL_TO_CANOPY_ID: Record<string, string> = {
  'Lean 4': 'Lean4',
  'Rocq 9': 'Rocq9',
  H_PURE: 'H_PURE',
  H_BASE: 'H_BASE',
  H_IND: 'H_IND',
  H_FULL: 'H_FULL',
  H_SUPER: 'H_SUPER',
  H_MAHLO: 'H_MAHLO',
  H_PI3: 'H_PI3',
  H_IMPRED: 'H_IMPRED',
  H_CLASSICAL: 'H_CLASSICAL',
  H_TG: 'H_TG',
  H_LC_MAHLO: 'H_LC_MAHLO',
  H_MEAS: 'H_MEAS',
  H_WOODIN: 'H_WOODIN',
  H_VOPENKA: 'H_VOPENKA',
  C_leaf: 'C_leaf',
  C_stem: 'C_stem',
  C_any: 'C_any',
  C_bad_ind: 'C_bad_ind',
  'Nat.add': 'D_NAT',
  'Nat.mul': 'D_NAT',
  'List.reverse': 'D_NAT',
  'Wasm.add_checked': 'D_CODEC',
  fast_dbl: 'D_FAST',
  buggy_dbl: 'D_BUGGY',
  'ext:sabotaged': 'D_SABO',
}

const TIER_IDS = new Set(CANOPY_TIERS.map(t => t.id))
const EXTERNAL_PROVER_IDS = new Set(['Lean4', 'Rocq9'])
const MICRO_CHECKER_IDS = new Set(['C_leaf', 'C_stem'])

/** Derive live audited edges directly from a graph-data.json snapshot. */
export function deriveGraphEdges(snapshot: RawGraphSnapshot): CanopyEdge[] {
  const byId = new Map<string, RawGraphNode>(snapshot.nodes.map(n => [n.id, n]))
  const out: CanopyEdge[] = []
  const seen = new Set<string>()
  const pushUnique = (e: CanopyEdge) => {
    const k = `${e.kind}:${e.from}:${e.to}`
    if (seen.has(k)) return
    seen.add(k)
    out.push(e)
  }

  const refutedPairs = new Set<string>()
  const inhabitsNotes = new Map<string, string[]>()

  for (const raw of snapshot.edges) {
    const srcNode = byId.get(raw.src)
    const dstNode = byId.get(raw.dst)
    if (!srcNode || !dstNode) continue
    const srcId = GRAPH_LABEL_TO_CANOPY_ID[srcNode.label]
    const dstId = GRAPH_LABEL_TO_CANOPY_ID[dstNode.label]
    const note = raw.note?.trim() || undefined

    // 1. Proved checker reductions (`src --[reduces:proved_by]--> dst`)
    if (raw.kind === 'reduces' && raw.statusTag === 'proved_by' && srcId && dstId && srcId !== dstId) {
      if (EXTERNAL_PROVER_IDS.has(dstId) && TIER_IDS.has(srcId)) {
        // Bare Lean 4 / Rocq 9 unconditionally prove Disp checker sound (0 extra axioms)
        pushUnique({ from: dstId, to: srcId, kind: 'proves_sound', source: 'graph', note })
      } else if (MICRO_CHECKER_IDS.has(srcId) && dstId === 'H_FULL') {
        // W-tree Kernel proves audit micro-checkers sound (C_leaf_sound / C_stem_sound)
        pushUnique({ from: 'H_FULL', to: srcId, kind: 'proves_sound', source: 'graph', note })
      } else if (TIER_IDS.has(srcId) && TIER_IDS.has(dstId)) {
        // Monotone stack inclusion (H_PURE -> H_BASE -> ... -> H_VOPENKA)
        pushUnique({ from: srcId, to: dstId, kind: 'stronger', source: 'graph', note })
      }
      continue
    }

    // 2. Literature strict dominance implications recorded in graph-data.json (`Lean 4 / Rocq 9 --> H_TG`)
    if (raw.kind === 'implies' && raw.statusTag === 'anchor' && srcId && dstId && srcId !== dstId) {
      if (EXTERNAL_PROVER_IDS.has(srcId) && TIER_IDS.has(dstId)) {
        pushUnique({ from: srcId, to: dstId, kind: 'stronger', source: 'graph', note })
      }
      continue
    }

    // 3. Refuted reductions between micro-checkers (used to verify mutual incomparability)
    if (raw.kind === 'reduces' && raw.statusTag === 'refuted' && srcId && dstId) {
      refutedPairs.add(`${srcId}->${dstId}`)
      continue
    }

    // 4. Live stdlib programs verified by Disp's kernel (`Nat.add`, `Nat.mul`, `List.reverse` inhabits `H_FULL`)
    if (raw.kind === 'inhabits' && raw.statusTag === 'proved_by' && srcId && dstId === 'H_FULL') {
      const arr = inhabitsNotes.get(srcId) ?? []
      arr.push(note || srcNode.label)
      inhabitsNotes.set(srcId, arr)
      continue
    }

    // 5. Verified program refinements (`Wasm.add_checked`, `fast_dbl`)
    if (raw.kind === 'refines' && raw.statusTag === 'proved_by' && srcId) {
      const code = CANOPY_DISP_CODE.find(c => c.id === srcId)
      if (code) {
        pushUnique({
          from: code.tier,
          to: srcId,
          kind: 'certifies',
          source: 'graph',
          note: note ? `live refinement proof (${note})` : 'live refinement proof',
        })
      }
      continue
    }

    // 6. Concrete bug refutations (`buggy_dbl`, `ext:sabotaged`)
    if ((raw.kind === 'refines' || raw.kind === 'simulates') && raw.statusTag === 'refuted' && srcId) {
      pushUnique({
        from: 'H_PURE',
        to: srcId,
        kind: 'refutes',
        source: 'graph',
        note: note || 'caught by concrete test',
      })
    }
  }

  // Mutual red-team refutation between Leaf-only and Stem-only => verified incomparable (∥)
  if (refutedPairs.has('C_leaf->C_stem') && refutedPairs.has('C_stem->C_leaf')) {
    pushUnique({
      from: 'C_leaf',
      to: 'C_stem',
      kind: 'incomp',
      source: 'graph',
      note: 'disjoint structural slices (red-team refuted both directions)',
    })
  }

  for (const [progId, notes] of inhabitsNotes.entries()) {
    pushUnique({
      from: 'H_FULL',
      to: progId,
      kind: 'certifies',
      source: 'graph',
      note: `live kernel audit (${notes.join(', ')})`,
    })
  }

  return out
}

/** Build the complete list of typed relations between landmarks for a given model. */
export function buildCanopyEdges(model: CredenceModelKey, snapshot: RawGraphSnapshot): CanopyEdge[] {
  const edges: CanopyEdge[] = []
  const seen = new Set<string>()
  const add = (e: CanopyEdge) => {
    const k = `${e.kind}:${e.from}:${e.to}`
    if (seen.has(k)) return
    seen.add(k)
    edges.push(e)
  }

  // ── 0. Live audited edges directly derived from graph-data.json ────────────
  for (const ge of deriveGraphEdges(snapshot)) {
    add(ge)
  }

  // ── 1. Additional strict-strength inclusions (micro-checkers & external HOL)
  add({ from: 'H_PURE', to: 'C_leaf', kind: 'stronger', source: 'hierarchy', note: 'adds leaf-only structural rule' })
  add({ from: 'H_PURE', to: 'C_stem', kind: 'stronger', source: 'hierarchy', note: 'adds stem-only structural rule' })
  add({ from: 'H_IMPRED', to: 'Isabelle', kind: 'stronger', source: 'literature', note: 'classical Zermelo HOL extends Fω' })
  add({ from: 'Isabelle', to: 'H_CLASSICAL', kind: 'stronger', source: 'literature', note: 'ZFC replacement + ω univs extends HOL' })

  // ── 2. Internal ladder soundness/consistency chain (⊢s) ────────────────────
  // Note: Lean 4 / Rocq 9 -> H_FULL & H_IMPRED and H_FULL -> C_leaf & C_stem
  // are already derived directly from graph-data.json above.
  // By Gödel 2, W-tree Kernel cannot prove itself sound; it proves weaker PA/Tree Recursion sound,
  // while Universe Factory and bare Lean 4 / Rocq 9 prove W-tree Kernel sound.
  add({
    from: 'H_FULL',
    to: 'H_IND',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'W-trees prove PA / Tree Recursion consistent (M_PA loops)',
  })
  add({
    from: 'H_SUPER',
    to: 'H_FULL',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'first Disp tier above Gödel 2 (proves M3_FULL loops)',
  })
  add({
    from: 'H_MAHLO',
    to: 'H_SUPER',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'Setzer KPM proves Universe Factory consistent',
  })
  add({
    from: 'H_PI3',
    to: 'H_MAHLO',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'Rathjen Π₃ proves Predicative Mahlo consistent',
  })
  add({
    from: 'H_IMPRED',
    to: 'H_PI3',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'Z₂ / Fω proves predicative Π₃ Reflection consistent',
  })
  add({
    from: 'H_CLASSICAL',
    to: 'H_IMPRED',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'ZFC + {Iₙ} proves Z₂ / Impredicative (Fω) consistent',
  })
  add({
    from: 'H_TG',
    to: 'H_CLASSICAL',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'Grothendieck universes prove ZFC consistent (M_ZF loops)',
  })
  add({
    from: 'H_LC_MAHLO',
    to: 'H_TG',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'proves Grothendieck Univs consistent (M_TG loops)',
  })
  add({
    from: 'H_MEAS',
    to: 'H_LC_MAHLO',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'proves Classical Mahlo consistent (M_Mahlo loops)',
  })
  add({
    from: 'H_WOODIN',
    to: 'H_MEAS',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'proves Measurable consistent (M_Meas loops)',
  })
  add({
    from: 'H_VOPENKA',
    to: 'H_WOODIN',
    kind: 'proves_sound',
    source: 'hierarchy',
    note: 'proves Woodin consistent (M_Woodin loops)',
  })

  // ── 3. Same proof strength (≃) ─────────────────────────────────────────────
  add({ from: 'Rocq9', to: 'Lean4', kind: 'equiv', source: 'literature', note: 'independent ZFC+{Iₙ} kernels' })
  add({ from: 'Lean4', to: 'H_CLASSICAL', kind: 'equiv', source: 'literature', note: 'same proof power, different TCB' })
  add({ from: 'Mizar', to: 'H_TG', kind: 'equiv', source: 'literature', note: 'Tarski–Grothendieck strength' })
  add({ from: 'Metamath', to: 'Mizar', kind: 'equiv', source: 'literature', note: 'set.mm TG library' })
  add({ from: 'Agda', to: 'H_SUPER', kind: 'equiv', source: 'literature', note: 'predicative MLTT + univs' })
  add({ from: 'ACL2', to: 'H_IND', kind: 'equiv', source: 'literature', note: 'ε₀ induction strength' })
  add({ from: 'Idris2', to: 'H_FULL', kind: 'equiv', source: 'literature', note: 'predicative totality' })
  add({ from: 'HOLLight', to: 'Isabelle', kind: 'equiv', source: 'literature', note: 'classical HOL' })
  add({ from: 'Twelf', to: 'H_BASE', kind: 'equiv', source: 'literature', note: 'loop-free LF' })

  // ── 4. High-altitude incomparable branches (∥) ─────────────────────────────
  add({ from: 'HoTT', to: 'H_CLASSICAL', kind: 'incomp', source: 'literature', note: 'Univalence vs Axiom K' })
  add({ from: 'VeqL', to: 'H_MEAS', kind: 'incomp', source: 'literature', note: 'Scott’s theorem: Measurable ⇒ V ≠ L' })

  // ── 5. Checks / settles (⊢: minimal Disp program tier + math milestones) ──
  for (const c of CANOPY_DISP_CODE) {
    if (c.kind === 'caught') {
      add({ from: 'H_PURE', to: c.id, kind: 'refutes', source: 'hierarchy', note: 'caught on concrete test' })
    } else {
      add({ from: c.tier, to: c.id, kind: 'certifies', source: 'hierarchy', note: 'minimal tier needed' })
    }
  }

  const ml = MODEL_LANDMARKS[model]
  for (const p of ml.math) {
    if (!p.open) {
      add({ from: p.tier, to: p.id, kind: 'certifies', source: 'literature' })
    }
  }

  // ── 6. Verified bug-hunters: stumps (⊬) and settled by (⊢) ─────────────────
  for (const h of ml.hunters) {
    add({ from: h.id, to: h.blocks, kind: 'blocks', source: 'hierarchy', note: 'loops iff theory consistent' })
    if (h.alsoBlocks) {
      for (const b of h.alsoBlocks) {
        add({ from: h.id, to: b, kind: 'blocks', source: 'hierarchy' })
      }
    }
    if (h.solvedBy) {
      add({ from: h.solvedBy, to: h.id, kind: 'certifies', source: 'hierarchy', note: 'proves bug-hunter loops' })
    }
  }

  // ── 7. Refutations by Ω ────────────────────────────────────────────────────
  add({ from: 'P_OMEGA', to: 'C_any', kind: 'refutes', source: 'graph', note: 'falsely accepts Ω' })
  add({ from: 'P_OMEGA', to: 'C_bad_ind', kind: 'refutes', source: 'graph', note: 'non-decreasing fixpoint' })

  return edges
}

/**
 * Compute the unproved assumption roots at the top/ends of the soundness proof chains:
 * every node that proves something sound (`out > 0`) with no incoming `proves_sound`
 * arrow (`in === 0`) among the active edges.
 */
export function computeSoundnessAssumptions(
  edges: CanopyEdge[],
  visibleIds?: Set<string>,
): Set<string> {
  const sources = new Set<string>()
  const proved = new Set<string>()
  for (const e of edges) {
    if (e.kind !== 'proves_sound') continue
    if (visibleIds && (!visibleIds.has(e.from) || !visibleIds.has(e.to))) continue
    sources.add(e.from)
    proved.add(e.to)
  }
  const assumptions = new Set<string>()
  for (const s of sources) {
    if (!proved.has(s)) assumptions.add(s)
  }
  return assumptions
}

/** Return all connections for one selected landmark, ready for the detail sidebar. */
export function getNodeConnections(
  nodeId: string,
  _model: CredenceModelKey,
  catalog: Map<string, CanopyNodeMeta>,
  edges: CanopyEdge[],
): NodeConnection[] {
  const out: NodeConnection[] = []
  const seen = new Set<string>()
  for (const e of edges) {
    if (e.from !== nodeId && e.to !== nodeId) continue
    const isOut = e.from === nodeId
    const otherId = isOut ? e.to : e.from
    const other = catalog.get(otherId)
    if (!other) continue
    const key = `${e.kind}:${otherId}:${isOut}`
    if (seen.has(key)) continue
    seen.add(key)

    let badge = ''
    let direction: 'out' | 'in' | 'sym' = isOut ? 'out' : 'in'
    if (e.kind === 'proves_sound') badge = isOut ? '⊢s proves sound' : '✓ proved sound by'
    else if (e.kind === 'stronger') badge = isOut ? '→ stronger' : '← weaker'
    else if (e.kind === 'equiv') {
      badge = '≃ same strength'
      direction = 'sym'
    } else if (e.kind === 'incomp') {
      badge = '∥ incomparable'
      direction = 'sym'
    } else if (e.kind === 'certifies') badge = isOut ? '⊢ checks' : '✓ checked by'
    else if (e.kind === 'blocks') badge = isOut ? '⊬ stumps' : '⊬ stumped by'
    else if (e.kind === 'refutes') badge = isOut ? '↯ refutes' : '↯ refuted by'

    out.push({
      otherId,
      otherName: other.name,
      otherKind: other.kind,
      edgeKind: e.kind,
      direction,
      badge,
      source: e.source,
      note: e.note,
    })
  }
  const order: Record<CanopyEdgeKind, number> = {
    proves_sound: 0,
    equiv: 1,
    incomp: 2,
    stronger: 3,
    certifies: 4,
    blocks: 5,
    refutes: 6,
  }
  out.sort((a, b) => order[a.edgeKind] - order[b.edgeKind] || a.otherName.localeCompare(b.otherName))
  return out
}

/** Compute live survival CDF + quantiles for a tier using src/graph/credence.ts. */
export function tierCredenceInfo(
  U: number,
  model: CredenceModelKey,
  w: number,
  k: number,
): {
  surv: (x: number) => number
  q10: number
  q50: number
  q90: number
  q10Text: string
  q50Text: string
  q90Text: string
  uText: string
} {
  const cfg = MODEL_CONFIGS[model]
  const c = tierCdf({ model, L: cfg.L, F: cfg.F, records: [{ U }], w, k })
  const q10 = credenceQuantile(c, 0.1)
  const q50 = credenceQuantile(c, 0.5)
  const q90 = credenceQuantile(c, 0.9)
  return {
    surv: (x: number) => 1 - c.cdf(x),
    q10,
    q50,
    q90,
    q10Text: fmtCompact(q10),
    q50Text: fmtCompact(q50),
    q90Text: fmtCompact(q90),
    uText: fmtCompact(U),
  }
}

export function kindLabel(kind: CanopyKind): string {
  switch (kind) {
    case 'tier':
      return 'Disp checker tier'
    case 'prover':
      return 'Sibling prover'
    case 'incomp':
      return 'Incomparable branch'
    case 'code':
      return 'Checked Disp program'
    case 'caught':
      return 'Rejected Disp bug'
    case 'math':
      return 'Math theorem'
    case 'open':
      return 'Open problem'
    case 'hunter':
      return 'Bug-hunter'
    case 'loop':
      return 'Counterexample loop'
    case 'refuted':
      return 'Refuted checker'
  }
}
