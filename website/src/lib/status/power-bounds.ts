// Proof-power equiconsistency strata, verified Busy Horizon bounds (BB / BT / BB_λ),
// and concrete terminating-program halting probes for Disp's 14-tier kernel ladder.
//
// Bounds verified as of 2026-12-09:
// - TM (`BB`): bbchallenge Logical_independence (NF ≤ 159, ZF ≤ 171, NF+CS ≤ 181, ZFC+I3 ≤ 276;
//   direct PA ≤ 184, Z2 ≤ 245, Mahlo ≤ 352, Woodin ≤ 450; solved L = 6).
// - BT / BB_λ: verified exact-disp golfed bug-hunters M2_X (470-node decoder reconstructing
//   bit-identical hash-consed C_X; 186/186 tree-eval + 400/400 BLC checks).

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
      short: 'BLC: 897.9k b (M2)',
      val: '897,940 bits (exact M2_VOPENKA)',
      note: 'Verified closed BLC hunter (+5.5k bits over H_WOODIN, 0.6% delta); ~280× above equiconsistent 3.2k floor.',
    },
    bt: {
      short: 'BT: 174.9k (516× golf)',
      val: '174,937 plain nodes (17,413 DAG)',
      note: 'Golfed 516× from 90.3M unshared nodes; decoder rebuilds exact C_VOPENKA.',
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
      'Every projective infinite two-player game has a winning strategy; proves measurable-cardinal bug-hunters never halt.',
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
      short: 'BLC: 892.4k b (M2)',
      val: '892,396 bits (exact M2_WOODIN)',
      note: 'Verified exact disp BLC hunter (+5.5k bits over H_MEAS).',
    },
    bt: {
      short: 'BT: 173.9k (519× golf)',
      val: '173,854 plain nodes (17,293 DAG)',
      note: 'Golfed 519× from 90.2M unshared nodes; +1,069 nodes over H_MEAS.',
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
    unlockShort: 'Analytic Determinacy · Mahlo (352 TM)',
    unlockDesc:
      "Proves Analytic Determinacy, Friedman's Stationary Ramsey Property (7,910 TM, YA16), and classical Mahlo (352 TM) non-halting.",
    blindShort: 'Projective Determinacy · ZFC+I3 (276)',
    blindDesc: 'Cannot prove full Projective Determinacy or its own bug-hunter M_Meas.',
    geometry:
      'A nontrivial elementary embedding j : V → M of the entire set universe into a transitive inner model — a global symmetry far cleaner than raw BB growth.',
    bb: {
      short: 'BB ≤ 276 (solves 352)',
      val: 'Envelope [6, 276] · proves Mahlo (352)',
      note: 'Proves the 352-state ZFC+Mahlo & 7,910-state YA16 SRP machines loop; bounded by ZFC+I3 (276).',
    },
    bblam: {
      short: 'BLC: 886.9k b (M2)',
      val: '886,906 bits (exact M2_MEAS)',
      note: 'Verified exact disp BLC hunter (+5.4k bits over H_LC_MAHLO).',
    },
    bt: {
      short: 'BT: 172.8k (522× golf)',
      val: '172,785 plain nodes (17,173 DAG)',
      note: 'Golfed 522× from 90.1M unshared nodes; +1,047 nodes over H_LC_MAHLO.',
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
    unlockShort: 'Friedman Mahlo BRT · M_TG loops',
    unlockDesc:
      "Proves Friedman's Mahlo-strength finite Boolean Relation Theory theorems and proves Tarski–Grothendieck consistent.",
    blindShort: 'Mahlo (352 TM) · NF+CS (181 TM)',
    blindDesc: "Cannot prove Friedman's SRP, Analytic Determinacy, or its own Mahlo consistency.",
    geometry:
      'One universe BigMahlo closed under GrothUniv(X) for every member X — stationary reflection of inaccessible cardinals.',
    bb: {
      short: 'BB ≤ 181 (direct 352)',
      val: 'Envelope [6, 181] · direct ≤ 352',
      note: 'Direct ZFC+Mahlo TM is 352 states; borrowed NF+CS (n-Mahlo) envelope gives ≤ 181 (Dec 2026).',
    },
    bblam: {
      short: 'BLC: 881.5k b (M2)',
      val: '881,545 bits (exact M2_LC_MAHLO)',
      note: 'Verified exact disp BLC hunter (+5.0k bits over H_TG).',
    },
    bt: {
      short: 'BT: 171.7k (524× golf)',
      val: '171,738 plain nodes (17,057 DAG)',
      note: 'Golfed 524× from 90.0M unshared nodes; +983 nodes over H_TG.',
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
    unlockShort: 'Solves BB(171) (M_ZF) · Finite BRT',
    unlockDesc:
      "Proves the 171-state ZF bug-hunter loops forever, plus finite Boolean Relation Theory theorems ZFC can't prove.",
    blindShort: 'NF+CS (181 TM) · Classical Mahlo',
    blindDesc: 'Cannot build one universe closed under GrothUniv(X) or prove its own bug-hunter M_TG.',
    geometry:
      'Every set/universe X sits inside a bigger Grothendieck universe GrothUniv(X) — clean closure for category theory & ∞-toposes.',
    bb: {
      short: 'Solves BB(171) · ≤ 181',
      val: 'Proves 171-state M_ZF loops! (≤ 181)',
      note: 'Decides the 171-state ZF machine (Dec 2026); bounded above by 181-state NF+CS (n-Mahlo).',
    },
    bblam: {
      short: 'BLC: 876.5k b (M2)',
      val: '876,502 bits (exact M2_TG)',
      note: 'Verified exact disp BLC hunter (+10.4k bits over H_CLASSICAL).',
    },
    bt: {
      short: 'BT: 170.8k (527× golf)',
      val: '170,755 plain nodes (16,948 DAG)',
      note: 'Golfed 527× from 90.0M unshared nodes; first rung above disp Lean/ZFC ceiling.',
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
    unlockShort: 'Erased LEM · Proves M_IMPRED loops',
    unlockDesc:
      'Adds non-computational Excluded Middle on IProp + ω set universes, matching full classical Lean 4 / Rocq 9.',
    blindShort: 'NF+CS (181 TM) · Own consistency',
    blindDesc: 'Matches Lean/Rocq strength (ZF ≤ 171 TM, NF+CS ≤ 181 TM); needs κ_ω above it for soundness.',
    geometry:
      'Erased double-negation elimination + ω-indexed set universes. Proving it sound takes a model strictly one inaccessible above ω inaccessibles (κ_ω).',
    bb: {
      short: 'BB ≤ 181 (ZF ≤ 171)',
      val: 'Envelope [6, 181] (ZF record: 171)',
      note: "ZF golf history: 7,910 (YA16) → 748 (O'Rear) → 745 (Riebel) → 643 → 187 (Dec 2) → 171 (Dec 7).",
    },
    bblam: {
      short: 'BLC: 866.1k b (M2)',
      val: '866,146 bits (exact M2_CLASSICAL)',
      note: 'Verified exact disp BLC hunter; 3,213-bit 1-Con(ZFC) BLC record-holder shows ~270× rewrite headroom.',
    },
    bt: {
      short: 'BT: 168.7k (532× golf)',
      val: '168,743 plain nodes (16,757 DAG)',
      note: 'Golfed 532× from 89.8M unshared nodes; first rung past bare Lean/Rocq ceiling.',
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
      short: 'Certifies M2_IMPRED (854k)',
      val: 'Verifies Tiers 1–8 (0 axioms)',
      note: 'Certifies all computational BLC/tree hunters below without extra axioms.',
    },
    bt: {
      short: 'Certifies 166.4k M2_IMPRED',
      val: 'Certifies H_FULL..H_IMPRED',
      note: "Both provers independently check Disp's compiled tree-calculus kernels.",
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
    blindShort: 'Classical LEM · NF (159) / Z₂ (245)',
    blindDesc: 'Still constructive (no Excluded Middle); direct Z₂ TM is 245 states (159 via NF envelope).',
    geometry:
      'Impredicative IProp: a claim can quantify over ALL claims including itself, kept safe by proof erasure. Reduces directly into bare Lean 4 & Rocq 9 Prop.',
    bb: {
      short: 'BB ≤ 159 (direct Z₂ 245)',
      val: 'Envelope [6, 159] · direct Z₂ ≤ 245',
      note: 'Direct Z₂ TM is 245 states; NF (159 states) gives tighter envelope if NF is consistent.',
    },
    bblam: {
      short: 'BLC: 853.6k b (M2)',
      val: '853,579 bits (exact M2_IMPRED)',
      note: 'Verified exact disp BLC hunter; proves strong normalization for all System Fω terms.',
    },
    bt: {
      short: 'BT: 166.4k (540× golf)',
      val: '166,356 plain nodes (16,525 DAG)',
      note: 'Golfed 540× from 89.7M unshared nodes; apex tier verified in bare Lean 4 & Rocq 9.',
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
    unlockShort: 'Rathjen Π₃ games · M_MAHLO loops',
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
      short: 'BLC: 840.0k b (M2)',
      val: '839,959 bits (exact M2_PI3)',
      note: 'Verified exact disp BLC hunter (+9.1k bits over H_MAHLO).',
    },
    bt: {
      short: 'BT: 163.7k (548× golf)',
      val: '163,702 plain nodes (16,227 DAG)',
      note: 'Golfed 548× from 89.7M unshared nodes; unconditionally verified in bare Lean 4 & Rocq 9.',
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
    unlockShort: 'Operator-closed Hydras · M_SUPER loops',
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
      short: 'BLC: 830.8k b (M2)',
      val: '830,836 bits (exact M2_MAHLO)',
      note: 'Verified exact disp BLC hunter (+19.2k bits over H_SUPER).',
    },
    bt: {
      short: 'BT: 161.9k (553× golf)',
      val: '161,917 plain nodes (16,031 DAG)',
      note: 'Golfed 553× from 89.6M unshared nodes; unconditionally verified in bare Lean 4 & Rocq 9.',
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
    unlockShort: 'Rule-rewriting Hydras · M2_FULL loops',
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
      short: 'BLC: 811.7k b (M2)',
      val: '811,681 bits (exact M2_SUPER)',
      note: 'Verified exact disp BLC hunter (+66.3k bits over H_FULL, mostly extension engine).',
    },
    bt: {
      short: 'BT: 158.1k (566× golf)',
      val: '158,135 plain nodes (15,666 DAG)',
      note: 'Highest shrink ratio (566× from 89.4M); certifies M2_FULL (145.9k nodes) loops!',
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
    unlockShort: 'Goodstein · Hydra · TREE(3) · Buchholz',
    unlockDesc:
      "Proves Goodstein's sequence, Kirby–Paris Hydra, Kruskal's TREE(3), and Buchholz's labeled Hydra all halt — plus PA (184 TM) & H_IND sound.",
    blindShort: 'M2_FULL (145.9k BT) · NF (159 TM)',
    blindDesc:
      'By Gödel 2, blind to its own 145,907-node hunter M2_FULL (14,584 shared DAG) and rule-rewriting super-Hydras.',
    geometry:
      'Infinitely-branching well-founded W-trees with structural unpacking (WOp.Unpack / WOp.App): lets countdown clocks survive wild intermediate explosions.',
    bb: {
      short: 'BB ≤ 159 (solves PA 184)',
      val: 'Envelope [6, 159] · beats TREE(3)',
      note: 'Proves halting of TREE(3), Buchholz Hydra, and PA (184 TM); bounded by NF (159).',
    },
    bblam: {
      short: 'BLC: 745.4k b (M2)',
      val: '745,405 bits (exact M2_FULL)',
      note: 'Verified exact disp BLC hunter (+141.7k bits over H_IND; 252-bit TC eval + Y).',
    },
    bt: {
      short: 'BT: 145.9k (306× golf)',
      val: '145,907 plain nodes (14,584 DAG)',
      note: 'Golfed 306× from 44.7M unshared nodes (core/kernel.lock.json total: 15,394 unique DAG).',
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
    blindShort: 'Goodstein · Hydra · PA (184 TM)',
    blindDesc:
      'Finite-tree countdowns stall at ε₀: Goodstein/Hydra and the 184-state PA machine (159 via NF) outrun it.',
    geometry:
      'Strict syntactic tree-subterm descent: every recursive call peels off at least one constructor, guaranteeing termination on finite trees.',
    bb: {
      short: 'BB ≤ 159 (direct PA 184)',
      val: 'Envelope [6, 159] · direct PA ≤ 184',
      note: 'Proves Ackermann halts; direct PA-independent TM is 184 states (159 via NF envelope).',
    },
    bblam: {
      short: 'BLC: 603.7k b (M2)',
      val: '603,703 bits (exact M2_IND)',
      note: 'Verified exact disp BLC hunter (+78.8k bits over H_BASE).',
    },
    bt: {
      short: 'BT: 118.2k (283× golf)',
      val: '118,179 plain nodes (11,654 DAG)',
      note: 'Golfed 283× from 33.5M unshared nodes; tiny tree-calculus Hydras still outrun H_IND.',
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
      short: 'BLC: 524.9k b (M2)',
      val: '524,878 bits (exact M2_BASE)',
      note: 'Verified exact checker hunter (+89.9k bits over H_PURE); consistency is provable in weak arithmetic.',
    },
    bt: {
      short: 'BT: 102.8k (284× golf)',
      val: '102,806 plain nodes (10,610 DAG)',
      note: 'Golfed 284× from 29.2M unshared nodes.',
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
      'Direct concrete replay of a finite evaluation trace — the minimal zero-search base handler (~50% of the top hunter!).',
    bb: {
      short: 'No horizon (ground only)',
      val: 'Ground halting traces only',
      note: 'Replays a single concrete halting run; cannot state universal non-halting.',
    },
    bblam: {
      short: 'BLC: 435.0k b (M2)',
      val: '434,962 bits (exact M2_PURE)',
      note: 'Base symbolic machine accounts for ~48% of the top Vopěnka hunter (897.9k bits)!',
    },
    bt: {
      short: 'BT: 85.2k (223× golf)',
      val: '85,229 plain nodes (8,740 DAG)',
      note: 'Golfed 223× from 19.0M unshared nodes using a 470-node compressed-DAG decoder.',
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
    label: 'Goodstein / Hydra / PA (184)',
    unlocksAt: 4,
    spineRank: 3,
    why: "Numbers explode past every PA / H_IND function before hitting 0 (184-state PA TM). H_FULL's W-types provide the Hydra countdown clock.",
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
    label: 'M2_FULL (145.9k BT)',
    unlocksAt: 5,
    spineRank: 4,
    why: "Verified golfed bug-hunter for disp's H_FULL core (145,907 plain tree nodes). By Gödel 2, H_FULL is blind to it; H_SUPER is the first tier above it.",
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
    label: 'BB(171) / M_ZF',
    unlocksAt: 10,
    spineRank: 10,
    why: "The live Dec 2026 171-state ZF bug-hunter is independent of ZFC/H_CLASSICAL. H_TG (Grothendieck universes) proves it loops forever.",
  },
  {
    id: 'mahlo352',
    label: 'ZFC+Mahlo (352 TM) / SRP',
    unlocksAt: 12,
    spineRank: 12,
    why: "Both the 352-state ZFC+Mahlo machine and Yedidia–Aaronson's 7,910-state SRP machine are settled at H_MEAS (measurable cardinal).",
  },
  {
    id: 'pd',
    label: 'Proj. Determinacy',
    unlocksAt: 13,
    spineRank: 13,
    why: 'Winning strategies for all projective infinite two-player games — provably requires Woodin cardinals (H_WOODIN).',
  },
]
