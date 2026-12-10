// Structured landmark catalog, typed relations, and credence helpers for the
// /status Proof-Power Canopy & Busy Horizon visualizer.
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
import { POWER_STRATA, type PowerStratum } from './power-bounds'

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

export type CanopyLayerKey = 'code' | 'provers' | 'incomp' | 'math' | 'hunters' | 'arrows'

export type CanopyEdgeKind =
  | 'stronger'
  | 'equiv'
  | 'incomp'
  | 'certifies'
  | 'blocks'
  | 'refutes'

export interface CanopyTierDef {
  id: string
  spineRank: number
  name: string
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
  stratum?: PowerStratum
}

export interface CanopyEdge {
  from: string
  to: string
  kind: CanopyEdgeKind
  note?: string
}

export interface NodeConnection {
  otherId: string
  otherName: string
  otherKind: CanopyKind
  edgeKind: CanopyEdgeKind
  direction: 'out' | 'in' | 'sym'
  badge: string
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

// ── 14 Real Disp Proof-Strength Tiers ────────────────────────────────────────
export const CANOPY_TIERS: CanopyTierDef[] = [
  {
    id: 'H_PURE',
    spineRank: 0,
    name: 'Concrete',
    raw: 'H_PURE',
    tag: 'Trace',
    imp: 96,
    tm: null,
    bt: null,
    blc: null,
    lCol: '#58b368',
    dCol: '#86c98f',
    desc: 'Replays concrete finite traces (like 2 + 2 = 4). Cannot quantify over arbitrary inputs or state that a program loops forever.',
  },
  {
    id: 'H_BASE',
    spineRank: 1,
    name: 'Loop-free',
    raw: 'H_BASE',
    tag: 'Π + Type_k',
    imp: 82,
    tm: null,
    bt: null,
    blc: null,
    lCol: '#45aa6a',
    dCol: '#7cc490',
    desc: 'Dependent functions and stratified universes with no recursion. Every accepted program halts statically.',
  },
  {
    id: 'H_IND',
    spineRank: 2,
    name: 'Recursion',
    raw: 'H_IND',
    tag: 'PA · ε₀',
    imp: 91,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.PA,
    blc: BLC_NATIVE.PA,
    lCol: '#2f9e6e',
    dCol: '#6ab992',
    desc: 'Guarded structural recursion over finite trees (Nat.add, List.reverse, Ackermann). Equivalent in halting power to Peano Arithmetic (ordinal ε₀).',
  },
  {
    id: 'H_FULL',
    spineRank: 3,
    name: 'Core (W-trees)',
    raw: 'H_FULL',
    tag: 'MLTT_W · live',
    imp: 100,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#299678',
    dCol: '#63b49b',
    workhorse: true,
    desc: 'Disp’s live pinned kernel (core/kernel.disp). Adds infinitely-branching W-trees, settling Goodstein, Hydra, TREE(3), and verified PA bug-hunters.',
  },
  {
    id: 'H_SUPER',
    spineRank: 4,
    name: 'Univ. Factory',
    raw: 'H_SUPER',
    tag: 'MLS (> Γ₀)',
    imp: 71,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#2e8f83',
    dCol: '#67aea3',
    desc: 'Palmgren super-universe closure: constructs fresh sub-universes on demand and is the first tier strong enough to prove Disp’s Core (M3_FULL) sound.',
  },
  {
    id: 'H_MAHLO',
    spineRank: 5,
    name: 'Pred. Fixed-Point',
    raw: 'H_MAHLO',
    tag: 'KPM',
    imp: 52,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#248788',
    dCol: '#60b8b5',
    desc: 'Predicative Mahlo reflection (Setzer KPM): reflects universe-building operators down to smaller fixed-point sub-universes while staying below classical ZFC.',
  },
  {
    id: 'H_PI3',
    spineRank: 6,
    name: 'Π₃ Reflection',
    raw: 'H_PI3',
    tag: 'KP + Π₃',
    imp: 48,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#1d7f8a',
    dCol: '#5fc8d8',
    desc: 'Top predicative proof-theory tier (Rathjen Π₃-reflection), reflecting ∀∃∀ universe properties downward.',
  },
  {
    id: 'H_IMPRED',
    spineRank: 7,
    name: 'Impredicative',
    raw: 'H_IMPRED',
    tag: 'Sys Fω · Z₂',
    imp: 88,
    tm: TM_BOUNDS.NF,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#267896',
    dCol: '#6abce0',
    desc: 'Erased impredicative propositions (IProp). Certifies every polymorphic System Fω program and Friedman’s SCG(13), verified with 0 extra axioms in bare Lean 4 and Rocq 9.',
  },
  {
    id: 'H_CLASSICAL',
    spineRank: 9,
    name: 'Classical ZFC',
    raw: 'H_CLASSICAL',
    tag: 'ZFC + {Iₙ}',
    imp: 99,
    tm: TM_BOUNDS.nMahlo,
    bt: BT_NATIVE.ZF,
    blc: BLC_NATIVE.ZF,
    lCol: '#d99a2b',
    dCol: '#e6b555',
    ceiling: true,
    desc: 'Classical Gödel ceiling matching full Lean 4 and Rocq 9 (ZFC + ω universes). Past this line, soundness requires explicit model assumptions.',
  },
  {
    id: 'H_TG',
    spineRank: 10,
    name: 'Grothendieck',
    raw: 'H_TG',
    tag: 'ZFC + TG',
    imp: 90,
    tm: TM_BOUNDS.nMahlo,
    bt: BT_NATIVE.TG,
    blc: BLC_NATIVE.TG,
    lCol: '#8872b8',
    dCol: '#a795e0',
    desc: 'Unbounded Grothendieck universes (Mizar / Metamath level). Proves the verified ZF bug-hunters (171 TM / 3,312 BT / 3,162 BLC) loop forever.',
  },
  {
    id: 'H_LC_MAHLO',
    spineRank: 11,
    name: 'Mahlo Cardinal',
    raw: 'H_LC_MAHLO',
    tag: 'ZFC + Mahlo',
    imp: 68,
    tm: TM_BOUNDS.nMahlo,
    bt: BT_NATIVE.Mahlo,
    blc: BLC_NATIVE.Mahlo,
    lCol: '#7c5cbf',
    dCol: '#b79df0',
    desc: 'Classical Mahlo cardinal (stationary inaccessible reflection). Settles Friedman’s Mahlo-strength finite Boolean Relation Theory and TG consistency.',
  },
  {
    id: 'H_MEAS',
    spineRank: 12,
    name: 'Measurable',
    raw: 'H_MEAS',
    tag: 'ZFC + Meas',
    imp: 85,
    tm: TM_BOUNDS.I3,
    bt: BT_NATIVE.Meas,
    blc: BLC_NATIVE.Meas,
    lCol: '#7350b8',
    dCol: '#be9ef2',
    desc: 'Measurable cardinal (0#). Settles Analytic Determinacy, Friedman’s SRP, and classical Mahlo bug-hunters (352 TM / 4,151 BT / 4,640 BLC).',
  },
  {
    id: 'H_WOODIN',
    spineRank: 13,
    name: 'Woodin',
    raw: 'H_WOODIN',
    tag: 'ZFC + Woodin',
    imp: 69,
    tm: TM_BOUNDS.I3,
    bt: 88107,
    blc: 892396,
    lCol: '#6944ae',
    dCol: '#c6a2f5',
    desc: 'Woodin cardinal. Settles Projective Determinacy for infinite two-player games and proves Measurable bug-hunters never halt.',
  },
  {
    id: 'H_VOPENKA',
    spineRank: 14,
    name: 'Vopěnka',
    raw: 'H_VOPENKA',
    tag: 'ZFC + VP',
    imp: 94,
    tm: TM_BOUNDS.I3,
    bt: 88814,
    blc: 897940,
    lCol: '#5e38a3',
    dCol: '#cfa9f8',
    desc: 'Vopěnka’s Principle: universal class reflection. Top rung currently formalized in Disp (still strictly below rank-into-rank I3 and Laver tables).',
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
    desc: 'Predicative dependent types with structural totality checking (roughly Core / W-tree strength).',
  },
  {
    id: 'Agda',
    name: 'Agda',
    tier: 'H_SUPER',
    imp: 84,
    angA: -127,
    angB: -122,
    rOff: 0,
    desc: 'Predicative Martin-Löf type theory with universes and induction-recursion — sits beside Disp’s Core / Univ. Factory tiers.',
  },
  {
    id: 'HOLLight',
    name: 'HOL Light',
    tier: 'H_IMPRED',
    imp: 46,
    angA: -146,
    angB: -138,
    rOff: 2,
    desc: 'Minimal classical Higher-Order Logic kernel (bounded Zermelo strength — strictly below full ZFC replacement).',
  },
  {
    id: 'Isabelle',
    name: 'Isabelle/HOL',
    tier: 'H_IMPRED',
    imp: 72,
    angA: -135,
    angB: -125,
    rOff: 6,
    desc: 'Classical Higher-Order Logic with type classes (Zermelo strength; strictly below ZFC with ω universes).',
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
    desc: 'Independent external trust root (ZFC + {Iₙ}). Verifies Disp tiers 1–8 unconditionally with zero added axioms.',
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
    desc: 'Second independent external trust root (Coq / Rocq 9, ZFC + {Iₙ}). Same proof power as Lean 4, independent software kernel.',
  },
  {
    id: 'Mizar',
    name: 'Mizar',
    tier: 'H_TG',
    imp: 80,
    angA: -118,
    angB: -119,
    rOff: 2,
    desc: 'Proof assistant built directly on Tarski–Grothendieck set theory — same logical shell as Disp’s Grothendieck tier.',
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
    desc: 'Micro-checker in Disp’s audit that accepts only leaf-shaped tree terms. Strictly incomparable with Stem-only (neither contains the other).',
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
    desc: 'Micro-checker in Disp’s audit that accepts only stem-shaped tree terms. Strictly incomparable with Leaf-only.',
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
    desc: 'Gödel’s Axiom of Constructibility (V = L). By Scott’s theorem, V = L is provably incompatible with a measurable cardinal — a concrete high-altitude incomparable branch.',
  },
]

// ── Real Disp Codebase Landmarks (from graph-data.json) ──────────────────────
export interface CodeLandmarkDef {
  id: string
  name: string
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
    name: '2+2=4',
    raw: 'ground',
    tier: 'H_PURE',
    imp: 55,
    xTm: 1.8,
    xBt: 3.5,
    xBlc: 12,
    angA: -62,
    angB: -70,
    kind: 'code',
    desc: 'Zero-search concrete evaluation trace right next to the focal origin.',
  },
  {
    id: 'D_CODEC',
    name: 'Nat↔U64 · Wasm',
    raw: 'Nat <-> U64',
    tier: 'H_BASE',
    imp: 68,
    xTm: 3.8,
    xBt: 7.5,
    xBlc: 26,
    angA: -114,
    angB: -110,
    kind: 'code',
    graphLabel: 'Nat <-> U64',
    desc: 'Verified integer codec and checked Wasm addition (Wasm.add_checked) in Disp’s trust graph — loop-free.',
  },
  {
    id: 'D_NAT',
    name: 'Nat.add · List.rev',
    raw: 'lib/nat.disp',
    tier: 'H_IND',
    imp: 83,
    xTm: 10,
    xBt: 32,
    xBlc: 105,
    angA: -76,
    angB: -72,
    kind: 'code',
    graphLabel: 'Nat.add',
    desc: 'Verified standard library functions (lib/nat.disp, lib/list.disp) certified by guarded structural recursion.',
  },
  {
    id: 'D_FAST',
    name: 'fast_dbl ≡ dbl',
    raw: 'fast_dbl',
    tier: 'H_IND',
    imp: 44,
    xTm: 8,
    xBt: 22,
    xBlc: 78,
    angA: -82,
    angB: -78,
    kind: 'code',
    graphLabel: 'fast_dbl',
    desc: 'Verified behavioral equivalence proof in Disp’s graph certifying fast_dbl against spec dbl.',
  },
  {
    id: 'D_KERNEL',
    name: 'core/kernel.disp',
    raw: 'check_module_eff',
    tier: 'H_FULL',
    imp: 88,
    xTm: 15,
    xBt: 115,
    xBlc: 310,
    angA: -78,
    angB: -69,
    kind: 'code',
    graphLabel: 'check_module_eff',
    desc: 'Disp’s live self-hosted checker (W-tree core), proved sound unconditionally in bare Lean 4 and Rocq 9.',
  },
  {
    id: 'D_BUGGY',
    name: 'buggy_dbl (caught)',
    raw: 'buggy_dbl',
    tier: 'H_PURE',
    imp: 59,
    xTm: 3.0,
    xBt: 5.5,
    xBlc: 19,
    angA: -41,
    angB: -37,
    kind: 'caught',
    graphLabel: 'buggy_dbl',
    desc: 'Faulty implementation included in Disp’s trust audit — rejected immediately on concrete counterexamples.',
  },
  {
    id: 'D_SABO',
    name: 'ext:sabotaged',
    raw: 'ext:sabotaged',
    tier: 'H_PURE',
    imp: 40,
    xTm: 2.3,
    xBt: 4.2,
    xBlc: 15,
    angA: -31,
    angB: -29,
    kind: 'caught',
    graphLabel: 'ext:sabotaged',
    desc: 'Sabotaged evaluator in Disp’s audit — caught by differential testing against disp:Machine.',
  },
]

// ── Model-Specific Verified Bug-Hunters & Math Landmarks ─────────────────────
export interface HunterDef {
  id: string
  name: string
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
        desc: 'Verified 159-state New Foundations bug-hunter (bbchallenge Dec 2026). Gives the tightest TM envelope for Recursion through Impredicative.',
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
        desc: 'Verified 171-state ZF bug-hunter (bbchallenge Dec 2026). Loops forever iff ZF is consistent; Grothendieck universes settle it.',
      },
      {
        id: 'M_NFCS',
        name: 'NF+CS (181)',
        imp: 77,
        x: 181,
        angA: -35,
        blocks: 'H_LC_MAHLO',
        alsoBlocks: ['H_CLASSICAL', 'H_TG'],
        desc: 'Verified 181-state n-Mahlo-strength bug-hunter — current TM envelope cliff for Classical ZFC through Mahlo Cardinal.',
      },
      {
        id: 'M_PA',
        name: 'PA direct (184)',
        imp: 47,
        x: 184,
        angA: -66,
        blocks: 'H_IND',
        solvedBy: 'H_FULL',
        desc: 'Direct 184-state Peano Arithmetic bug-hunter. Core (W-trees) proves it loops forever.',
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
        desc: 'Verified 276-state rank-into-rank I3 machine (Dec 2026) — sits past even Vopěnka’s Principle.',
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
        desc: 'Outgrows first-order primitive recursion, but higher-order structural recursion in Recursion (ε₀) certifies it.',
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
        desc: 'The 3n + 1 conjecture (conceptual placement) — still open whether PA or ZFC decides it.',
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
        desc: 'Kirby–Paris Goodstein sequence: unprovable in Peano Arithmetic, settled by Core (W-trees).',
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
        desc: 'Kirby–Paris regenerating-head Hydra game: unprovable in PA, settled by Core (W-trees).',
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
        desc: 'Kruskal labeled-tree theorem — needs transfinite induction past ε₀, settled by Disp’s Core (W-trees).',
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
        desc: 'Strong normalization for polymorphic λ-calculus — unlocked by Impredicative.',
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
        desc: 'Subcubic graph game requiring second-order arithmetic (Z₂ / Impredicative).',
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
        desc: 'Martin’s Analytic Determinacy — equivalent in strength to a measurable cardinal / 0#.',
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
        desc: 'Friedman’s Stationary Ramsey Property (7,910-state YA16 TM) — settled at Measurable.',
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
        desc: 'Rank-into-rank I3 embeddings and Laver table period growth — strictly beyond Disp’s Vopěnka canopy.',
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
        desc: 'Verified native strict tree-calculus PA bug-hunter (3,148 △-nodes, FinSet ≡ PA). Core (W-trees) settles it.',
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
        desc: 'Verified native strict tree-calculus ZF bug-hunter (3,312 △-nodes, 641 DAG). Grothendieck settles it.',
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
        name: 'M3_FULL (73k)',
        imp: 72,
        x: 73158,
        angA: -59,
        blocks: 'H_FULL',
        solvedBy: 'H_SUPER',
        desc: 'Bit-identical exact-Disp Core bug-hunter (73,158 △-nodes, 14,584 shared DAG). Univ. Factory proves it loops.',
      },
      {
        id: 'M_VP',
        name: 'M3_VP (89k)',
        imp: 86,
        x: 88814,
        angA: -46,
        blocks: 'H_VOPENKA',
        desc: 'Bit-identical exact-Disp Vopěnka bug-hunter (88,814 △-nodes, 17,413 DAG).',
      },
    ],
    math: [
      { id: 'P_BB5', name: '2+2=4', tier: 'H_PURE', imp: 80, x: 6, angA: -53, angB: -56, open: false, desc: 'Concrete tree-calculus trace inside the solved frontier L = 10.' },
      { id: 'P_ACK', name: 'Ackermann', tier: 'H_IND', imp: 76, x: 52, angA: -56, angB: -62, open: false, desc: 'Certified by Recursion (PA / System T).' },
      { id: 'P_GOOD', name: 'Goodstein', tier: 'H_FULL', imp: 64, x: 110, angA: -66, angB: -58, open: false, desc: 'Settled by Core (W-trees).' },
      { id: 'P_TREE', name: 'TREE(3)', tier: 'H_FULL', imp: 90, x: 185, angA: -58, angB: -53, open: false, desc: 'Settled by Core (W-trees).' },
      { id: 'P_FOM', name: 'System Fω', tier: 'H_IMPRED', imp: 84, x: 520, angA: -59, angB: -57, open: false, desc: 'Unlocked by Impredicative.' },
      { id: 'P_BRT', name: 'Finite BRT', tier: 'H_LC_MAHLO', imp: 54, x: 1050, angA: -54, angB: -55, open: false, desc: 'Settled at Mahlo Cardinal.' },
      { id: 'P_AD', name: 'Analytic Det.', tier: 'H_MEAS', imp: 74, x: 1750, angA: -63, angB: -56, open: false, desc: 'Settled at Measurable.' },
      { id: 'P_PD', name: 'Projective Det.', tier: 'H_WOODIN', imp: 68, x: 12000, angA: -55, angB: -55, open: false, desc: 'Settled at Woodin.' },
      { id: 'P_LAVER', name: 'Laver / I3', tier: 'H_VOPENKA', imp: 82, x: 115000, angA: -58, angB: -55, open: true, desc: 'Rank-into-rank territory strictly beyond Disp’s Vopěnka canopy.' },
    ],
  },
  blc: {
    hunters: [
      { id: 'M_PA', name: 'PA (2.95k b)', imp: 88, x: BLC_NATIVE.PA, angA: -61, blocks: 'H_IND', solvedBy: 'H_FULL', desc: 'Verified closed Tromp BLC PA bug-hunter (2,945 bits, 690/690 checks).' },
      { id: 'M_ZF', name: 'ZF (3.16k b)', imp: 96, x: BLC_NATIVE.ZF, angA: -50, blocks: 'H_CLASSICAL', alsoBlocks: ['Lean4', 'Rocq9'], solvedBy: 'H_TG', desc: 'Verified closed Tromp BLC ZF bug-hunter (3,162 bits — 51 bits under the ~3,213-bit reference).' },
      { id: 'M_TG', name: 'TG (4.09k b)', imp: 78, x: BLC_NATIVE.TG, angA: -41, blocks: 'H_TG', solvedBy: 'H_LC_MAHLO', desc: 'Verified closed BLC ZF+Univ hunter (4,085 bits, 703/703 checks).' },
      { id: 'M_MAH', name: 'Mahlo (4.64k)', imp: 55, x: BLC_NATIVE.Mahlo, angA: -34, blocks: 'H_LC_MAHLO', solvedBy: 'H_MEAS', desc: 'Verified closed BLC ZF+Mahlo hunter (4,640 bits, 703/703 checks).' },
      { id: 'M_MEAS', name: 'Meas (4.76k b)', imp: 85, x: BLC_NATIVE.Meas, angA: -28, blocks: 'H_MEAS', solvedBy: 'H_WOODIN', desc: 'Verified closed BLC ZF+Meas hunter (4,757 bits, 716/716 checks).' },
      { id: 'M_VP', name: 'M2_VP (898k)', imp: 86, x: 897940, angA: -47, blocks: 'H_VOPENKA', desc: 'Exact-Disp Vopěnka closed BLC hunter (897,940 bits).' },
    ],
    math: [
      { id: 'P_BB5', name: 'BLC(36)', tier: 'H_PURE', imp: 82, x: 34, angA: -53, angB: -56, open: false, desc: 'Solved small Binary Lambda Calculus frontier (L = 37 bits).' },
      { id: 'P_ACK', name: 'Ackermann', tier: 'H_IND', imp: 76, x: 160, angA: -56, angB: -62, open: false, desc: 'Certified by Recursion.' },
      { id: 'P_TREE', name: 'TREE(3)', tier: 'H_FULL', imp: 90, x: 420, angA: -60, angB: -53, open: false, desc: 'Settled by Core (W-trees).' },
      { id: 'P_FOM', name: 'System Fω', tier: 'H_IMPRED', imp: 84, x: 1150, angA: -58, angB: -57, open: false, desc: 'Unlocked by Impredicative.' },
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
    desc: 'Claims every term halts — immediately refuted in Disp’s audit by the looping term Ω = (λx.xx)(λx.xx).',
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
    desc: 'Accepts non-decreasing recursion (fix f = f(fix f)) — second concrete refuted checker in Disp’s audit.',
  },
]

export const QUICK_JUMP_IDS = [
  'H_FULL',
  'H_CLASSICAL',
  'Lean4',
  'M_ZF',
  'P_TREE',
  'P_ANTI',
  'VeqL',
  'C_any',
] as const

const STRATUM_BY_ID = new Map(POWER_STRATA.map(s => [s.id, s]))

/** Build complete landmark metadata map for a given computation model. */
export function buildCanopyCatalog(model: CredenceModelKey): Map<string, CanopyNodeMeta> {
  const m = new Map<string, CanopyNodeMeta>()
  for (const t of CANOPY_TIERS) {
    m.set(t.id, {
      id: t.id,
      name: t.name,
      raw: t.raw,
      tag: t.tag,
      kind: 'tier',
      imp: t.imp,
      desc: t.desc,
      graphLabel: t.raw,
      tierDef: t,
      stratum: STRATUM_BY_ID.get(t.id),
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
    desc: 'Minimal non-halting loop (λx.xx)(λx.xx) — concrete counterexample that refutes unsound checkers.',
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

/** Build the complete list of typed relations between landmarks for a given model. */
export function buildCanopyEdges(model: CredenceModelKey): CanopyEdge[] {
  const edges: CanopyEdge[] = []

  // Main 14-tier strictly stronger spine
  for (let i = 0; i + 1 < CANOPY_TIERS.length; i++) {
    edges.push({ from: CANOPY_TIERS[i]!.id, to: CANOPY_TIERS[i + 1]!.id, kind: 'stronger' })
  }

  // Micro-checkers strictly weaker than Core / branching from Concrete
  edges.push({ from: 'H_PURE', to: 'C_leaf', kind: 'stronger', note: 'structural leaf slice' })
  edges.push({ from: 'H_PURE', to: 'C_stem', kind: 'stronger', note: 'structural stem slice' })

  // Proof-strength equivalences (≃)
  edges.push({ from: 'Rocq9', to: 'Lean4', kind: 'equiv', note: 'independent ZFC+{Iₙ} kernels' })
  edges.push({ from: 'Lean4', to: 'H_CLASSICAL', kind: 'equiv', note: 'same proof power, different TCB' })
  edges.push({ from: 'Mizar', to: 'H_TG', kind: 'equiv', note: 'Tarski–Grothendieck strength' })
  edges.push({ from: 'Metamath', to: 'Mizar', kind: 'equiv', note: 'set.mm TG library' })
  edges.push({ from: 'Agda', to: 'H_SUPER', kind: 'equiv', note: 'predicative MLTT + univs' })
  edges.push({ from: 'D_KERNEL', to: 'H_FULL', kind: 'equiv', note: 'live implementation' })

  // Incomparabilities (∥)
  edges.push({ from: 'C_leaf', to: 'C_stem', kind: 'incomp', note: 'disjoint structural slices' })
  edges.push({ from: 'HoTT', to: 'H_CLASSICAL', kind: 'incomp', note: 'Univalence vs Axiom K' })
  edges.push({ from: 'VeqL', to: 'H_MEAS', kind: 'incomp', note: 'Scott’s theorem: Measurable ⇒ V ≠ L' })

  // Certifies (⊢) — Disp code + classic math milestones
  for (const c of CANOPY_DISP_CODE) {
    if (c.kind === 'caught') {
      edges.push({ from: 'H_PURE', to: c.id, kind: 'refutes', note: 'caught on concrete test' })
    } else if (c.id !== 'D_KERNEL') {
      edges.push({ from: c.tier, to: c.id, kind: 'certifies' })
    }
  }
  const ml = MODEL_LANDMARKS[model]
  for (const p of ml.math) {
    if (!p.open) {
      edges.push({ from: p.tier, to: p.id, kind: 'certifies' })
    }
  }

  // Verified bug-hunters: blocks (⊬) and solvedBy (⊢)
  for (const h of ml.hunters) {
    edges.push({ from: h.id, to: h.blocks, kind: 'blocks', note: 'loops iff theory consistent' })
    if (h.alsoBlocks) {
      for (const b of h.alsoBlocks) {
        edges.push({ from: h.id, to: b, kind: 'blocks' })
      }
    }
    if (h.solvedBy) {
      edges.push({ from: h.solvedBy, to: h.id, kind: 'certifies', note: 'proves bug-hunter loops' })
    }
  }

  // Refutations by Ω
  edges.push({ from: 'P_OMEGA', to: 'C_any', kind: 'refutes', note: 'falsely accepts Ω' })
  edges.push({ from: 'P_OMEGA', to: 'C_bad_ind', kind: 'refutes', note: 'non-decreasing fixpoint' })

  // Prover proximity certifications (Lean 4 & Rocq 9 verify Core/Impredicative unconditionally)
  edges.push({ from: 'Lean4', to: 'H_IMPRED', kind: 'certifies', note: '0 extra axioms' })
  edges.push({ from: 'Rocq9', to: 'H_IMPRED', kind: 'certifies', note: '0 extra axioms' })
  edges.push({ from: 'ACL2', to: 'H_IND', kind: 'equiv', note: 'ε₀ induction strength' })
  edges.push({ from: 'Idris2', to: 'H_FULL', kind: 'equiv', note: 'predicative totality' })
  edges.push({ from: 'Isabelle', to: 'H_IMPRED', kind: 'stronger', note: 'classical Zermelo HOL' })
  edges.push({ from: 'HOLLight', to: 'Isabelle', kind: 'equiv', note: 'classical HOL' })
  edges.push({ from: 'Twelf', to: 'H_BASE', kind: 'equiv', note: 'loop-free LF' })

  return edges
}

/** Return all connections for one selected landmark, ready for the detail sidebar. */
export function getNodeConnections(
  nodeId: string,
  model: CredenceModelKey,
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
    if (e.kind === 'stronger') badge = isOut ? '→ stronger' : '← weaker'
    else if (e.kind === 'equiv') {
      badge = '≃ same strength'
      direction = 'sym'
    } else if (e.kind === 'incomp') {
      badge = '∥ incomparable'
      direction = 'sym'
    } else if (e.kind === 'certifies') badge = isOut ? '⊢ certifies' : '✓ certified by'
    else if (e.kind === 'blocks') badge = isOut ? '⊬ blocks' : '⊬ blocked by'
    else if (e.kind === 'refutes') badge = isOut ? '↯ refutes' : '↯ refuted by'

    out.push({
      otherId,
      otherName: other.name,
      otherKind: other.kind,
      edgeKind: e.kind,
      direction,
      badge,
      note: e.note,
    })
  }
  const order: Record<CanopyEdgeKind, number> = {
    equiv: 0,
    incomp: 1,
    stronger: 2,
    certifies: 3,
    blocks: 4,
    refutes: 5,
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
      return 'Disp tier'
    case 'prover':
      return 'Sibling prover'
    case 'incomp':
      return 'Incomparable branch'
    case 'code':
      return 'Disp code'
    case 'caught':
      return 'Caught bug'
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
