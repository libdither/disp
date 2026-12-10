// Proof-power equiconsistency strata, verified Busy Horizon bounds (BB / BT / BB_λ),
// and concrete terminating-program halting probes for Disp's 14-tier kernel ladder.
//
// Machine-verified bounds (2026-12-09):
// - TM (`BB`): bbchallenge Logical_independence (NF ≤ 159, ZF ≤ 171, NF+CS ≤ 181, ZFC+I3 ≤ 276;
//   direct PA ≤ 184, Z2 ≤ 245, Mahlo ≤ 352, Woodin ≤ 450; solved L = 6).
// - Native equiconsistent `BT` (strict pure tree-calculus △-nodes, verified on tc.py):
//   PA (FinSet) 3,148; Z2 (FinSet+IProp) 3,368; ZF 3,312; ZF+TG 3,804; ZF+Mahlo 4,151; ZF+Meas 4,216.
// - Native equiconsistent `BB_λ` (closed Tromp BLC bits, 689-716/716 checks each):
//   PA (ZF-Inf) 2,945; ZF 3,162 (51 bits under 3,213 ref); ZF+Univ 4,085; ZF+Mahlo 4,640; ZF+Meas 4,757.
// - Exact-Disp `M3_X` (bit-identical hash-consed C_X reconstruction, verified on tc.py):
//   46,349..88,814 △-nodes (~2× smaller than M2_X; M3_PURE BLC 127,191 bits).

export type BoundMetric = 'bb' | 'bt' | 'bblam'

export interface MetricBound {
  short: string
  val: string
  note: string
}

export interface PowerStratum {
  rank: number
  spineRank: number
  id: string
  band: 'core' | 'comp' | 'ceiling' | 'rel'
  bandLabel: string
  workhorse?: boolean
  ax?: string
  axFull?: string
  nick: string
  handler?: string
  equiv: string[]
  unlockShort: string
  unlockDesc: string
  blindShort: string
  blindDesc: string
  geometry: string
  bb: MetricBound
  bblam: MetricBound
  bt: MetricBound
  model: string
  cut: string
  status: string
}

export interface HaltingProbe {
  id: string
  label: string
  unlocksAt: number
  spineRank: number
  why: string
}

export const POWER_STRATA: PowerStratum[] = [
  {
    rank: 14,
    spineRank: 14,
    id: 'H_VOPENKA',
    band: 'rel',
    bandLabel: 'Large Cardinal',
    ax: 'VP',
    axFull: "Vopěnka's Principle",
    nick: 'Universal class reflection',
    handler: '+ h_vopenka',
    equiv: ['ZFC + VP', 'Cat. reflection'],
    unlockShort: 'M_Woodin loops · Class embeddings',
    unlockDesc:
      'Every proper class of structures has an elementary embedding; proves Woodin (450 TM) & supercompact bug-hunters never halt.',
    blindShort: 'Rank-into-rank I3 (276 TM) · Laver tables',
    blindDesc:
      'Blind to its own M_Vopenka — and ZFC+I3 (276-state TM) and Laver table period growth sit higher still.',
    geometry:
      'Global categorical reflection symmetry: any proper class of structures repeats via an elementary embedding. Proved relatively sound via a short structural translation into VopenkaModel.',
    bb: {
      short: 'BB ≤ 276 (via ZFC+I3)',
      val: 'Envelope [6, 276] (if ZFC+I3 cons.)',
      note: 'Bounded above by the 276-state ZFC+I3 machine (Dec 2026); proves Woodin (450 TM) loops.',
    },
    bblam: {
      short: 'BLC: 897.9k b (Disp M2)',
      val: '897,940 bits (exact M2_VOPENKA)',
      note: 'Verified closed exact-Disp BLC hunter (no standalone native VP lambda hunter built yet).',
    },
    bt: {
      short: 'BT: 88.8k (Disp M3)',
      val: '88,814 △-nodes (M3_VOPENKA · 17,413 DAG)',
      note: 'Verified bit-identical C_VOPENKA hunter — 1.97× smaller than M2 (174.9k), 1,017× smaller than unshared.',
    },
    model: 'VopenkaModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + VP, Rocq 9 + VP]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 13,
    spineRank: 13,
    id: 'H_WOODIN',
    band: 'rel',
    bandLabel: 'Large Cardinal',
    ax: 'Woodin',
    axFull: 'Woodin cardinal',
    nick: 'Infinite-game determinacy',
    handler: '+ h_woodin',
    equiv: ['ZFC + Woodin', 'Projective Determinacy (PD)'],
    unlockShort: 'Projective Determinacy · M_Meas loops',
    unlockDesc:
      'Every projective infinite two-player game has a winning strategy; proves measurable-cardinal bug-hunters (4,216 BT / 4,757 BLC) never halt.',
    blindShort: "Vopěnka's Principle · Woodin (450 TM)",
    blindDesc: 'Cannot prove its own consistency (450-state direct TM; 276 via ZFC+I3) or Vopěnka reflection.',
    geometry:
      'Localized elementary embeddings for every predicate A ⊆ V_δ — giving clean determinacy proofs for infinite games, translated structurally into WoodinModel.',
    bb: {
      short: 'BB ≤ 276 (direct 450)',
      val: 'Envelope [6, 276] · direct ≤ 450',
      note: 'Direct ZFC+Woodin TM is 450 states; borrowed ZFC+I3 envelope gives ≤ 276 (Dec 2026).',
    },
    bblam: {
      short: 'BLC: 892.4k b (Disp M2)',
      val: '892,396 bits (exact M2_WOODIN)',
      note: 'Verified closed exact-Disp BLC hunter (proves 4,757-bit native ZF+Meas BLC hunter loops).',
    },
    bt: {
      short: 'BT: 88.1k (Disp M3)',
      val: '88,107 △-nodes (M3_WOODIN · 17,293 DAG)',
      note: 'Verified bit-identical C_WOODIN hunter (1.97× smaller than M2); proves 4,216-node native ZF+Meas tree hunter loops.',
    },
    model: 'WoodinModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + Woodin, Rocq 9 + Woodin]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 12,
    spineRank: 12,
    id: 'H_MEAS',
    band: 'rel',
    bandLabel: 'Large Cardinal',
    ax: 'Meas',
    axFull: 'Measurable cardinal',
    nick: 'Universe-wide ultrafilters',
    handler: '+ h_meas',
    equiv: ['ZFC + Measurable', 'Analytic Determinacy', '0# exists'],
    unlockShort: 'Analytic Determinacy · Mahlo (352 TM / 4,151 BT)',
    unlockDesc:
      "Proves Analytic Determinacy, Friedman's Stationary Ramsey Property (7,910 TM, YA16), and classical Mahlo (352 TM / 4,151 BT / 4,640 BLC) non-halting.",
    blindShort: 'Projective Determinacy · Meas (4,216 BT / 4,757 BLC)',
    blindDesc: 'Cannot prove full Projective Determinacy or its own measurable bug-hunter (4,216 BT / 4,757 BLC / 276 I3 TM).',
    geometry:
      'A nontrivial elementary embedding j : V → M of the entire set universe into a transitive inner model — a global symmetry far cleaner than raw BB growth.',
    bb: {
      short: 'BB ≤ 276 (solves 352)',
      val: 'Envelope [6, 276] · proves Mahlo (352)',
      note: 'Proves the 352-state ZFC+Mahlo & 7,910-state YA16 SRP machines loop; bounded by ZFC+I3 (276).',
    },
    bblam: {
      short: 'BLC ≤ 4,757 b (native)',
      val: '4,757 bits (native ZF+Meas · M2: 886.9k)',
      note: 'Verified closed BLC hunter (+1,595 bits over ZF, 716/716 checks — 186× smaller than exact-Disp M2).',
    },
    bt: {
      short: 'BT ≤ 4,216 (native)',
      val: '4,216 △-nodes (native ZF+Meas · M3: 87.4k)',
      note: 'Verified strict pure tree-calculus hunter (+904 nodes over ZF; exact-Disp M3_MEAS is 87,419 nodes).',
    },
    model: 'MeasurableModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + Meas, Rocq 9 + Meas]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 11,
    spineRank: 11,
    id: 'H_LC_MAHLO',
    band: 'rel',
    bandLabel: 'Large Cardinal',
    ax: 'Mahlo',
    axFull: 'Classical Mahlo cardinal',
    nick: 'Stationary inaccessible universes',
    handler: '+ h_lc_mahlo',
    equiv: ['ZFC + Mahlo', 'Friedman Mahlo BRT'],
    unlockShort: 'Friedman Mahlo BRT · TG (3,804 BT / 4,085 BLC) loops',
    unlockDesc:
      "Proves Friedman's Mahlo-strength finite Boolean Relation Theory theorems and proves Tarski–Grothendieck (3,804 BT / 4,085 BLC) consistent.",
    blindShort: 'Mahlo (352 TM / 4,151 BT / 4,640 BLC)',
    blindDesc: "Cannot prove Friedman's SRP, Analytic Determinacy, or its own Mahlo consistency.",
    geometry:
      'One universe BigMahlo closed under GrothUniv(X) for every member X — stationary reflection of inaccessible cardinals.',
    bb: {
      short: 'BB ≤ 181 (direct 352)',
      val: 'Envelope [6, 181] · direct ≤ 352',
      note: 'Direct ZFC+Mahlo TM is 352 states; borrowed NF+CS (n-Mahlo) envelope gives ≤ 181 (Dec 2026).',
    },
    bblam: {
      short: 'BLC ≤ 4,640 b (native)',
      val: '4,640 bits (native ZF+Mahlo · M2: 881.5k)',
      note: 'Verified closed BLC hunter (+1,478 bits over ZF, 703/703 checks — 190× smaller than exact-Disp M2).',
    },
    bt: {
      short: 'BT ≤ 4,151 (native)',
      val: '4,151 △-nodes (native ZF+Mahlo · M3: 86.8k)',
      note: 'Verified strict pure tree-calculus hunter (+839 nodes over ZF; exact-Disp M3_LC_MAHLO is 86,815 nodes).',
    },
    model: 'ClassicalMahloModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + Mahlo, Rocq 9 + Mahlo]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 10,
    spineRank: 10,
    id: 'H_TG',
    band: 'rel',
    bandLabel: 'Large Cardinal',
    ax: 'TG',
    axFull: 'Tarski–Grothendieck universes',
    nick: 'Unbounded Grothendieck universes',
    handler: '+ h_tg',
    equiv: ['ZFC + TG', 'Mizar', 'Metamath (TG)', 'Lean + Grothendieck'],
    unlockShort: 'Solves ZF (171 TM / 3,312 BT / 3,162 BLC)',
    unlockDesc:
      "Proves the 171-state ZF TM, 3,312-node ZF tree hunter, and 3,162-bit ZF BLC hunter all loop forever, plus finite BRT.",
    blindShort: 'TG (3,804 BT / 4,085 BLC) · NF+CS (181 TM)',
    blindDesc: 'Cannot build one universe closed under GrothUniv(X) or prove its own TG bug-hunter.',
    geometry:
      'Every set/universe X sits inside a bigger Grothendieck universe GrothUniv(X) — clean closure for category theory & ∞-toposes.',
    bb: {
      short: 'Solves BB(171) · ≤ 181',
      val: 'Proves 171-state M_ZF loops! (≤ 181)',
      note: 'Decides the 171-state ZF machine (Dec 2026); bounded above by 181-state NF+CS (n-Mahlo).',
    },
    bblam: {
      short: 'BLC ≤ 4,085 b (native)',
      val: '4,085 bits (native ZF+Univ · M2: 876.5k)',
      note: 'Verified closed BLC hunter (+923 bits over ZF, 703/703 checks); proves 3,162-bit ZF BLC hunter loops.',
    },
    bt: {
      short: 'BT ≤ 3,804 (native)',
      val: '3,804 △-nodes (native ZF+TG · M3: 86.2k)',
      note: 'Verified strict pure tree-calculus hunter (+492 nodes over ZF; exact-Disp M3_TG is 86,180 nodes).',
    },
    model: 'TGModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + TG, Rocq 9 + TG]',
    status: 'Sealed GrothUniv(X) closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 9,
    spineRank: 9,
    id: 'H_CLASSICAL',
    band: 'rel',
    bandLabel: 'Classical Ceiling',
    ax: 'κ_ω',
    axFull: 'κ_ω (inaccessible above ω inaccessibles)',
    nick: 'Classical math (ZFC + ω univs)',
    handler: '+ h_classical',
    equiv: ['ZFC + {Iₙ}', 'Lean 4 + Classical', 'Rocq 9 + Classical'],
    unlockShort: 'Erased LEM · Proves Z₂ (3,368 BT) loops',
    unlockDesc:
      'Adds non-computational Excluded Middle on IProp + ω set universes, matching full classical Lean 4 / Rocq 9.',
    blindShort: 'ZF (171 TM / 3,312 BT / 3,162 BLC)',
    blindDesc: 'Matches Lean/Rocq strength (ZF ≤ 171 TM, 3,312 BT, 3,162 BLC); needs κ_ω above it for soundness.',
    geometry:
      'Erased double-negation elimination + ω-indexed set universes. Proving it sound takes a model strictly one inaccessible above ω inaccessibles (κ_ω).',
    bb: {
      short: 'BB ≤ 181 (ZF ≤ 171)',
      val: 'Envelope [6, 181] (ZF record: 171)',
      note: "ZF golf history: 7,910 (YA16) → 748 (O'Rear) → 745 (Riebel) → 643 → 187 (Dec 2) → 171 (Dec 7).",
    },
    bblam: {
      short: 'BLC ≤ 3,162 b (native)',
      val: '3,162 bits (native ZF · M2: 866.1k)',
      note: 'Verified closed ZF BLC hunter (689/689 checks) — 51 bits under ~3,213-bit 1-Con(ZFC) reference, 274× smaller than M2.',
    },
    bt: {
      short: 'BT ≤ 3,312 (native)',
      val: '3,312 △-nodes (native ZF · M3: 85.0k)',
      note: 'Verified strict pure tree-calculus ZF hunter (641 DAG, 0/20,000 mismatches — 51× smaller than M2, 26× smaller than M3).',
    },
    model: 'OmegaInaccModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + κ_ω, Rocq 9 + κ_ω]',
    status: 'Erased lem_witness + SetUniv(k) sealed; relative soundness modulo κ_ω.',
  },
  {
    rank: 8.5,
    spineRank: 8,
    id: 'CEILING',
    band: 'ceiling',
    bandLabel: 'Gödel Ceiling',
    nick: 'Gödel Ceiling of Bare Provers',
    equiv: ['Lean 4 (bare)', 'Rocq 9 (bare)', '≃ ZFC + {Iₙ}'],
    unlockShort: 'Unconditional soundness for Tiers 1–8 (0 axioms)',
    unlockDesc:
      'Bare Lean 4 and Rocq 9 independently verify H_PURE through H_IMPRED with ZERO added axioms. Above this line, Gödel 2 forces explicit model hypotheses.',
    blindShort: 'Their own consistency (Con(Lean 4))',
    blindDesc: 'Neither Lean 4 nor Rocq 9 can prove themselves sound without an extra inaccessible κ_ω.',
    geometry:
      'Two completely independent software kernels sitting at the same logical strength — incomparable in software trust (forming a poset diamond above H_IMPRED), equivalent in proof power.',
    bb: {
      short: 'BB ≤ 181 (ZF ≤ 171)',
      val: 'Envelope [6, 181] (bare provers)',
      note: 'Both provers sit at ZFC + ω inaccessibles (bounded by 181-state NF+CS machine).',
    },
    bblam: {
      short: 'BLC ≤ 3,162 b (ZF)',
      val: 'Certifies Tiers 1–8 (0 axioms)',
      note: 'Native ZF BLC hunter is 3,162 bits; provers verify all computational kernels below with 0 extra axioms.',
    },
    bt: {
      short: 'BT ≤ 3,312 (ZF)',
      val: 'Certifies M3_IMPRED (83.5k)',
      note: 'Both provers independently check Disp tree-calculus kernels below without extra axioms.',
    },
    model: 'Root Trust Anchors (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Dual independent external trust roots — checked by ./core/verify_ext.sh --strict.',
  },
  {
    rank: 8,
    spineRank: 7,
    id: 'H_IMPRED',
    band: 'comp',
    bandLabel: 'Computational Apex',
    nick: 'Polymorphic self-referential claims',
    handler: '+ h_impred',
    equiv: ['System Fω', 'Z₂ (2nd-order arith.)', 'CoC Prop'],
    unlockShort: 'System F/Fω halting · Friedman SCG(13)',
    unlockDesc:
      "Proves every polymorphic System F / Fω program terminates, and settles Friedman's Subcubic Graph game SCG(13).",
    blindShort: 'Classical LEM · Z₂ (245 TM / 3,368 BT)',
    blindDesc: 'Still constructive (no Excluded Middle); direct Z₂ hunters sit at 245 TM states / 3,368 BT nodes (3,312 via ZF).',
    geometry:
      'Impredicative IProp: a claim can quantify over ALL claims including itself, kept safe by proof erasure. Reduces directly into bare Lean 4 & Rocq 9 Prop.',
    bb: {
      short: 'BB ≤ 159 (direct Z₂ 245)',
      val: 'Envelope [6, 159] · direct Z₂ ≤ 245',
      note: 'Direct Z₂ TM is 245 states; NF (159 states) gives tighter envelope if NF is consistent.',
    },
    bblam: {
      short: 'BLC ≤ 3,162 b (via ZF)',
      val: 'Envelope ≤ 3,162 bits (M2: 853.6k)',
      note: 'Bounded by verified 3,162-bit native ZF BLC hunter; proves strong normalization for all System Fω terms.',
    },
    bt: {
      short: 'BT ≤ 3,312 (direct Z₂ 3,368)',
      val: '3,312 ZF · direct Z₂ 3,368 (M3: 83.5k)',
      note: 'Verified strict native Z₂ FinSet+IProp hunter is 3,368 △-nodes (49× smaller than M2; M3_IMPRED is 83,476).',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Apex computational tier! Unconditional soundness in ExtProofs.lean & ExtProofs.v.',
  },
  {
    rank: 7,
    spineRank: 6,
    id: 'H_PI3',
    band: 'comp',
    bandLabel: 'Computational Ext',
    nick: 'Game-reflecting clock factories',
    handler: '+ h_pi3',
    equiv: ['KP + Π₃-Ref', 'Rathjen weakly-compact'],
    unlockShort: 'Rathjen Π₃ games · M3_MAHLO loops',
    unlockDesc:
      "Proves Rathjen's Π₃-collapsing ordinal games terminate and proves predicative Mahlo (H_MAHLO) consistent.",
    blindShort: 'System Fω halting · NF (159 TM)',
    blindDesc: 'Top landmark of pure predicative proof theory — still below impredicative System Fω.',
    geometry:
      'Constructive weakly-compact reflection: reflects ∀∃∀ properties of universes down to a smaller sub-universe.',
    bb: {
      short: 'BB ≤ 159 (via NF)',
      val: 'Envelope [6, 159] (past KPM)',
      note: 'Top predicative halting ceiling; bounded by 159-state NF / 171-state ZF machines.',
    },
    bblam: {
      short: 'BLC ≤ 3,162 b (via ZF)',
      val: 'Envelope ≤ 3,162 bits (M2: 840.0k)',
      note: 'Bounded by verified 3,162-bit native ZF BLC hunter; exact-Disp M2_PI3 is 839,959 bits.',
    },
    bt: {
      short: 'BT ≤ 3,312 (M3: 81.7k)',
      val: 'Envelope ≤ 3,312 (M3_PI3: 81,690)',
      note: 'Bounded by native ZF (3,312); exact bit-identical C_PI3 hunter M3_PI3 is 81,690 △-nodes (2× smaller than M2).',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Unconditional soundness proved in Lean 4 & Rocq 9 (sealed closure).',
  },
  {
    rank: 6,
    spineRank: 5,
    id: 'H_MAHLO',
    band: 'comp',
    bandLabel: 'Computational Ext',
    nick: 'Fixed-point clock factories',
    handler: '+ h_mahlo',
    equiv: ['KPM', 'Setzer Predicative Mahlo'],
    unlockShort: 'Operator-closed Hydras · M3_SUPER loops',
    unlockDesc:
      'For any universe-building function F : Mahlo → Mahlo, reflects a smaller sub-universe SubMahlo(F) closed under F.',
    blindShort: 'Π₃-reflection · NF (159 TM)',
    blindDesc: 'Reflects single-step universe operators, not full Π₃ search-and-response games.',
    geometry:
      'Predicative Mahlo reflection: every universe-upgrading operator F has a smaller fixed-point universe inside Mahlo.',
    bb: {
      short: 'BB ≤ 159 (via NF)',
      val: 'Envelope [6, 159] (KPM level)',
      note: 'Constructive Mahlo ceiling; far above TREE(3) and Buchholz Hydra.',
    },
    bblam: {
      short: 'BLC ≤ 3,162 b (via ZF)',
      val: 'Envelope ≤ 3,162 bits (M2: 830.8k)',
      note: 'Bounded by verified 3,162-bit native ZF BLC hunter; exact-Disp M2_MAHLO is 830,836 bits.',
    },
    bt: {
      short: 'BT ≤ 3,312 (M3: 80.8k)',
      val: 'Envelope ≤ 3,312 (M3_MAHLO: 80,781)',
      note: 'Bounded by native ZF (3,312); exact bit-identical C_MAHLO hunter M3_MAHLO is 80,781 △-nodes (2× smaller than M2).',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Unconditional soundness proved in Lean 4 & Rocq 9 (sealed SubMahlo closure).',
  },
  {
    rank: 5,
    spineRank: 4,
    id: 'H_SUPER',
    band: 'comp',
    bandLabel: 'Computational Ext',
    nick: 'On-the-fly clock factories',
    handler: '+ h_super',
    equiv: ['MLS (> Γ₀)', 'Palmgren Super-Universe'],
    unlockShort: 'Rule-rewriting Hydras · M3_FULL (73.2k) loops',
    unlockDesc:
      "Adds SubUniv(A, B) to spin up fresh universes dynamically — first rung that proves disp's entire H_FULL core sound.",
    blindShort: 'Mahlo fixed-point reflection · NF (159)',
    blindDesc: 'Builds new universes dynamically, but cannot reflect arbitrary Mahlo operators F : U → U.',
    geometry:
      "A universe closed under a universe-formation operator SubUniv(A, B) — packaging all of H_FULL's Hydra clocks into a reusable factory.",
    bb: {
      short: 'BB ≤ 159 (via NF)',
      val: 'Envelope [6, 159] (above MLTT_W)',
      note: 'Proves MLTT_W bug-hunter TMs loop; bounded above by 159-state NF / 171-state ZF.',
    },
    bblam: {
      short: 'BLC ≤ 3,162 b (via ZF)',
      val: 'Envelope ≤ 3,162 bits (M2: 811.7k)',
      note: 'Bounded by verified 3,162-bit native ZF BLC hunter; exact-Disp M2_SUPER is 811,681 bits.',
    },
    bt: {
      short: 'BT ≤ 3,312 (M3: 78.7k)',
      val: 'Envelope ≤ 3,312 (M3_SUPER: 78,695)',
      note: 'Certifies M3_FULL (73,158 △-nodes) loops! Exact M3_SUPER is 78,695 △-nodes (2.01× smaller than M2).',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Unconditional soundness proved in Lean 4 & Rocq 9 (sealed SubUniv closure).',
  },
  {
    rank: 4,
    spineRank: 3,
    id: 'H_FULL',
    band: 'core',
    bandLabel: 'Pinned Core · Daily Workhorse',
    workhorse: true,
    nick: 'Hydra clocks (W-types)',
    handler: '+ h_w',
    equiv: ['MLTT_W', 'check_module_eff', 'disp-kernel:<sha>', '≃ ID_<ω'],
    unlockShort: 'Goodstein · Hydra · TREE(3) · PA (3,148 BT / 2,945 BLC)',
    unlockDesc:
      "Proves Goodstein's sequence, Kirby–Paris Hydra, Kruskal's TREE(3), and PA bug-hunters (184 TM / 3,148 BT / 2,945 BLC) all halt/loop.",
    blindShort: 'M3_FULL (73.2k BT) · ZF (3,312 BT) · NF (159 TM)',
    blindDesc:
      'By Gödel 2, blind to its own 73,158-node hunter M3_FULL (14,584 shared DAG) and rule-rewriting super-Hydras.',
    geometry:
      'Infinitely-branching well-founded W-trees with structural unpacking (WOp.Unpack / WOp.App): lets countdown clocks survive wild intermediate explosions.',
    bb: {
      short: 'BB ≤ 159 (solves PA 184)',
      val: 'Envelope [6, 159] · beats TREE(3)',
      note: 'Proves halting of TREE(3), Buchholz Hydra, and PA (184 TM); bounded by NF (159).',
    },
    bblam: {
      short: 'BLC ≤ 3,162 b (solves 2,945)',
      val: 'Envelope ≤ 3,162 bits (M2: 745.4k)',
      note: 'Proves 2,945-bit native PA BLC hunter loops; exact-Disp M2_FULL is 745,405 bits.',
    },
    bt: {
      short: 'BT ≤ 3,312 (M3: 73.2k)',
      val: 'Envelope ≤ 3,312 · M3_FULL: 73,158 △-nodes',
      note: 'Proves 3,148-node native PA tree hunter loops; exact M3_FULL is 73,158 △-nodes (2× smaller than M2, 1,098× smaller than unshared).',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (core/lean/Spec.lean:check_eff_sound)',
    cut: '[Lean 4, Rocq 9]',
    status: 'LIVE PRODUCTION CORE in core/kernel.disp — full W-type eliminator verified in Lean 4 & Rocq 9.',
  },
  {
    rank: 3,
    spineRank: 2,
    id: 'H_IND',
    band: 'core',
    bandLabel: 'Pinned Core',
    nick: 'Normal structural recursion',
    handler: '+ h_ind',
    equiv: ['PA (Peano Arith.)', 'HAω', 'Gödel System T (ε₀)'],
    unlockShort: 'add, sort, compilers, Ackermann(m, n)',
    unlockDesc:
      "All everyday recursion plus Ackermann's function via higher-order fix — equivalent in halting power to Peano Arithmetic (ordinal ε₀).",
    blindShort: 'Goodstein · Hydra · PA (184 TM / 3,148 BT / 2,945 BLC)',
    blindDesc:
      'Finite-tree countdowns stall at ε₀: Goodstein/Hydra and verified PA hunters (184 TM / 3,148 BT / 2,945 BLC) outrun it.',
    geometry:
      'Strict syntactic tree-subterm descent: every recursive call peels off at least one constructor, guaranteeing termination on finite trees.',
    bb: {
      short: 'BB ≤ 159 (direct PA 184)',
      val: 'Envelope [6, 159] · direct PA ≤ 184',
      note: 'Proves Ackermann halts; direct PA-independent TM is 184 states (159 via NF envelope).',
    },
    bblam: {
      short: 'BLC ≤ 2,945 b (native PA)',
      val: '2,945 bits (native ZF−Inf · M2: 603.7k)',
      note: 'Verified closed BLC hunter (690/690 checks — 205× smaller than exact-Disp M2_IND).',
    },
    bt: {
      short: 'BT ≤ 3,148 (native PA)',
      val: '3,148 △-nodes (native FinSet · M3: 60.3k)',
      note: 'Verified strict pure tree-calculus PA hunter (Kirby 2009 ≡ PA, 37.5× smaller than M2; M3_IND is 60,265).',
    },
    model: 'Unconditional → H_FULL → Lean 4 & Rocq 9',
    cut: '[Lean 4, Rocq 9]',
    status: 'LIVE in core/kernel.disp — guarded structural fixpoint induction.',
  },
  {
    rank: 2,
    spineRank: 1,
    id: 'H_BASE',
    band: 'core',
    bandLabel: 'Pinned Core',
    nick: 'Loop-free functions & types',
    handler: '+ h_pi + h_univ',
    equiv: ['Dep. λ-calc + Type_k (no fix)'],
    unlockShort: 'Higher-order fn & Type_k (no loops)',
    unlockDesc:
      'Dependent functions (Pi) and cumulative finite universes Type_0 : Type_1 : ... — every program halts because recursion is absent.',
    blindShort: 'add(m, n) · cannot state "runs forever"',
    blindDesc: 'Cannot express universal halting or basic loops like addition — no BB independence horizon.',
    geometry:
      'Acyclic call graphs + stratified universes: termination holds statically without any countdown measure.',
    bb: {
      short: 'No horizon (no loops)',
      val: 'Cannot state "runs forever"',
      note: 'Without induction/recursion, universal non-halting is not even expressible.',
    },
    bblam: {
      short: 'BLC: 524.9k b (Disp M2)',
      val: '524,878 bits (exact M2_BASE)',
      note: 'Verified exact checker hunter; consistency is provable in weak arithmetic.',
    },
    bt: {
      short: 'BT: 55.1k (Disp M3)',
      val: '55,099 △-nodes (M3_BASE · 10,610 DAG)',
      note: 'Verified bit-identical C_BASE hunter — 1.87× smaller than M2 (102.8k).',
    },
    model: 'Unconditional → H_FULL → Lean 4 & Rocq 9',
    cut: '[Lean 4, Rocq 9]',
    status: 'LIVE in core/kernel.disp — Pi + cumulative universes.',
  },
  {
    rank: 1,
    spineRank: 0,
    id: 'H_PURE',
    band: 'core',
    bandLabel: 'Pinned Core',
    nick: 'Concrete tree calculator',
    handler: 'h_pure only',
    equiv: ['QF Trees', 'C_equiv_a ⇄ C_equiv_b (mutual sim)'],
    unlockShort: 'Concrete checks (2 + 2 = 4, pairs, Eq)',
    unlockDesc:
      'Verifies concrete tree evaluation, equality, Sigma pairs, and decidable ground predicates — includes mutual-simulation capsules.',
    blindShort: 'Any ∀x claim · no halting horizon',
    blindDesc: 'Cannot quantify over arbitrary inputs or check a function body symbolically.',
    geometry:
      'Direct concrete replay of a finite evaluation trace — the minimal zero-search base handler (~52% of the top M3 hunter!).',
    bb: {
      short: 'No horizon (ground only)',
      val: 'Ground halting traces only',
      note: 'Replays a single concrete halting run; cannot state universal non-halting.',
    },
    bblam: {
      short: 'BLC: 127.2k b (Disp M3)',
      val: '127,191 bits (exact M3_PURE)',
      note: 'Verified bit-identical M3_PURE BLC hunter — 3.42× smaller than M2_PURE (435.0k bits)!',
    },
    bt: {
      short: 'BT: 46.3k (Disp M3)',
      val: '46,349 △-nodes (M3_PURE · 8,740 DAG)',
      note: 'Verified bit-identical C_PURE hunter — 1.84× smaller than M2 (85.2k), 410× smaller than unshared.',
    },
    model: 'Unconditional → H_FULL → Lean 4 & Rocq 9',
    cut: '[Lean 4, Rocq 9]',
    status: 'LIVE in core/kernel.disp — minimal trusted base handler.',
  },
]

export const HALTING_PROBES: HaltingProbe[] = [
  {
    id: 'add',
    label: 'add(m, n)',
    unlocksAt: 3,
    spineRank: 2,
    why: 'Needs structural recursion (h_ind). Loop-free H_BASE cannot prove a general loop over Nat.',
  },
  {
    id: 'ack',
    label: 'Ackermann(m, n)',
    unlocksAt: 3,
    spineRank: 2,
    why: 'Outgrows first-order primitive recursion, but higher-order structural recursion in H_IND (≅ System T / PA) certifies it.',
  },
  {
    id: 'goodstein',
    label: 'PA (184 TM / 3,148 BT / 2,945 BLC)',
    unlocksAt: 4,
    spineRank: 3,
    why: "Goodstein/Hydra and our verified PA bug-hunters (184 TM / 3,148 △-nodes / 2,945 BLC bits) outrun H_IND. H_FULL's W-types settle them.",
  },
  {
    id: 'tree3',
    label: 'TREE(3)',
    unlocksAt: 4,
    spineRank: 3,
    why: 'Labeled Kruskal tree-embedding needs transfinite induction past ε₀ — unlocked by H_FULL (≅ MLTT_W).',
  },
  {
    id: 'm_full',
    label: 'M3_FULL (73.2k BT Disp core)',
    unlocksAt: 5,
    spineRank: 4,
    why: "Verified bit-identical golfed bug-hunter for disp's H_FULL core (73,158 △-nodes). By Gödel 2, H_FULL is blind to it; H_SUPER is the first tier above it.",
  },
  {
    id: 'sysf',
    label: 'System F Halting',
    unlocksAt: 8,
    spineRank: 7,
    why: 'Proving every polymorphic System F / Fω term halts needs impredicative IProp (H_IMPRED) — verified with 0 extra axioms in bare Lean 4 & Rocq 9.',
  },
  {
    id: 'bb171',
    label: 'ZF (171 TM / 3,312 BT / 3,162 BLC)',
    unlocksAt: 10,
    spineRank: 10,
    why: 'Our verified 3,312-node ZF tree hunter, 3,162-bit ZF BLC hunter, and 171-state ZF TM are independent of ZFC/H_CLASSICAL; H_TG settles all three.',
  },
  {
    id: 'mahlo352',
    label: 'Mahlo (352 TM / 4,151 BT / 4,640 BLC)',
    unlocksAt: 12,
    spineRank: 12,
    why: "Our verified ZF+Mahlo tree/BLC hunters (4,151 BT / 4,640 BLC), 352-state TM, and YA16's 7,910-state SRP machine are settled at H_MEAS.",
  },
  {
    id: 'pd',
    label: 'Proj. Determinacy / Meas (4,216 BT)',
    unlocksAt: 13,
    spineRank: 13,
    why: 'Projective Determinacy and our verified 4,216-node / 4,757-bit ZF+Meas hunters require Woodin cardinals (H_WOODIN).',
  },
]
