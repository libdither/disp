// Proof-power equiconsistency strata, Busy Horizon bounds (BB / BT / BB_λ),
// and concrete terminating-program halting probes for Disp's 14-tier kernel ladder.

export type BoundMetric = 'bb' | 'bt' | 'bblam'

export interface MetricBound {
  short: string
  val: string
  note: string
}

export interface PowerStratum {
  rank: number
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
  why: string
}

export const POWER_STRATA: PowerStratum[] = [
  {
    rank: 14,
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
      'Every proper class of structures has an elementary embedding; proves Woodin & supercompact bug-hunters never halt.',
    blindShort: 'Rank-into-rank I3 · Laver tables',
    blindDesc:
      'Blind to its own M_Vopenka — and finite Laver table period growth sits higher still (I3).',
    geometry:
      'Global categorical reflection symmetry: any proper class of structures repeats via an elementary embedding. Proved relatively sound via a short structural translation into VopenkaModel.',
    bb: {
      short: 'BB ≲ ~900–1.5k (est.)',
      val: 'Solves M_Woodin; blind at M_VP',
      note: 'Adding VP to a golfed ZFC checker adds ~hundreds of TM states; exact min unknown.',
    },
    bblam: {
      short: 'BLC: +VP over ZFC',
      val: 'Beats λ-Woodin',
      note: 'Small bit overhead over BLC-ZFC; certifies Woodin BLC proof searchers.',
    },
    bt: {
      short: 'BT: ~17.5k DAG',
      val: 'Proves M_Woodin loops',
      note: 'Compiled power_kernels.disp stack; exact DAG bound measurable directly.',
    },
    model: 'VopenkaModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + VP, Rocq 9 + VP]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 13,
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
      'Every projective infinite two-player game has a winning strategy; proves measurable bug-hunters never halt.',
    blindShort: "Vopěnka's Principle · M_Woodin",
    blindDesc: 'Cannot prove its own consistency or Vopěnka proper-class reflection.',
    geometry:
      'Localized elementary embeddings for every predicate A ⊆ V_δ — giving clean determinacy proofs for infinite games, translated structurally into WoodinModel.',
    bb: {
      short: 'BB ≲ ~850–1.4k (est.)',
      val: 'Solves M_Meas; blind at M_Woodin',
      note: "A few hundred TM states above Ridenour's 643-state ZFC checker.",
    },
    bblam: {
      short: 'BLC: +Woodin over ZFC',
      val: 'Beats λ-Meas',
      note: 'Certifies BLC proof-search non-halting up to measurable cardinals.',
    },
    bt: {
      short: 'BT: ~17.2k DAG',
      val: 'Proves M_Meas loops',
      note: 'One handler layer above H_MEAS in core/power_kernels.disp.',
    },
    model: 'WoodinModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + Woodin, Rocq 9 + Woodin]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 12,
    id: 'H_MEAS',
    band: 'rel',
    bandLabel: 'Large Cardinal',
    ax: 'Meas',
    axFull: 'Measurable cardinal',
    nick: 'Universe-wide ultrafilters',
    handler: '+ h_meas',
    equiv: ['ZFC + Measurable', 'Analytic Determinacy', '0# exists'],
    unlockShort: 'Analytic Determinacy · Friedman SRP',
    unlockDesc:
      "Proves Analytic Determinacy, Friedman's Stationary Ramsey Property (SRP), and classical Mahlo consistency.",
    blindShort: 'Projective Determinacy · M_Meas',
    blindDesc: 'Cannot prove full Projective Determinacy or its own bug-hunter M_Meas.',
    geometry:
      'A nontrivial elementary embedding j : V → M of the entire set universe into a transitive inner model — a global symmetry far cleaner than raw BB growth.',
    bb: {
      short: 'BB ≤ 5,372 (SRP, YA16)',
      val: 'Beats SRP (5,372 TM) & M_Mahlo',
      note: "Yedidia–Aaronson built a 5,372-state TM for Friedman's SRP (below Meas); golfed ~800–1k.",
    },
    bblam: {
      short: 'BLC: beats λ-SRP',
      val: 'Solves λ-SRP & λ-Mahlo',
      note: 'Proves non-halting past stationary Ramsey BLC machines.',
    },
    bt: {
      short: 'BT: ~16.9k DAG',
      val: 'Proves M_LCMahlo loops',
      note: 'Adds h_meas handler over H_LC_MAHLO.',
    },
    model: 'MeasurableModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + Meas, Rocq 9 + Meas]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 11,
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
    blindShort: 'SRP (5,372 TM) · Measurable',
    blindDesc: "Cannot prove Friedman's SRP or Analytic Determinacy.",
    geometry:
      'One universe BigMahlo closed under GrothUniv(X) for every member X — stationary reflection of inaccessible cardinals.',
    bb: {
      short: 'BB ≲ ~750–1k (est.)',
      val: 'Solves M_TG; below SRP (5,372)',
      note: "Sits between ZFC+TG and Yedidia–Aaronson's 5,372-state SRP machine.",
    },
    bblam: {
      short: 'BLC: +Mahlo over TG',
      val: 'Beats λ-TG',
      note: 'Proves non-halting of TG contradiction searchers in BLC.',
    },
    bt: {
      short: 'BT: ~16.6k DAG',
      val: 'Proves M_TG loops',
      note: 'Adds h_lc_mahlo handler over H_TG.',
    },
    model: 'ClassicalMahloModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + Mahlo, Rocq 9 + Mahlo]',
    status: 'Sealed universe closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 10,
    id: 'H_TG',
    band: 'rel',
    bandLabel: 'Large Cardinal',
    ax: 'TG',
    axFull: 'Tarski–Grothendieck universes',
    nick: 'Unbounded Grothendieck universes',
    handler: '+ h_tg',
    equiv: ['ZFC + TG', 'Mizar', 'Metamath (TG)', 'Lean + Grothendieck'],
    unlockShort: 'Solves BB(643) (M_ZFC) · Finite BRT',
    unlockDesc:
      "Proves Ridenour's 643-state ZFC bug-hunter loops forever, plus finite Boolean Relation Theory theorems ZFC can't prove.",
    blindShort: 'Classical Mahlo · M_TG',
    blindDesc: 'Cannot build one universe closed under GrothUniv(X) or prove its own bug-hunter M_TG.',
    geometry:
      'Every set/universe X sits inside a bigger Grothendieck universe GrothUniv(X) — clean closure for category theory & ∞-toposes.',
    bb: {
      short: 'Solves BB(643) · M_ZFC',
      val: 'Proves 643-state M_ZFC loops!',
      note: "Breaks right past the ZFC horizon (643 Ridenour / 745 Riebel / 748 O'Rear).",
    },
    bblam: {
      short: 'Solves λ-ZFC (~1.6k b)',
      val: 'Breaks past BLC-ZFC horizon',
      note: 'Decides BLC ZFC-consistency terms that bare ZFC/Lean are blind to.',
    },
    bt: {
      short: 'BT: ~16.3k DAG',
      val: 'Proves M_CLASSICAL loops',
      note: "First rung above disp's Lean/ZFC-strength horizon.",
    },
    model: 'TGModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + TG, Rocq 9 + TG]',
    status: 'Sealed GrothUniv(X) closure + dual relative soundness proofs (0 global axioms).',
  },
  {
    rank: 9,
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
    blindShort: 'BB(643) (M_ZFC) · Own consistency',
    blindDesc: 'Blind to ZFC-independent BB(643) and cannot prove itself sound without κ_ω above it.',
    geometry:
      'Erased double-negation elimination + ω-indexed set universes. Proving it sound takes a model strictly one inaccessible above ω inaccessibles (κ_ω).',
    bb: {
      short: 'BB ≤ 643 (Ridenour)',
      val: 'Blind at ≤ 643 states (ZFC)',
      note: "Golf history: 7,910 (YA16) → 748 (O'Rear) → 745 (Riebel) → 643 (Ridenour).",
    },
    bblam: {
      short: 'BLC: ~1.6k–2k bits',
      val: 'Matches BLC-ZFC blind spot',
      note: 'Same equiconsistency horizon as ZFC + ω inaccessibles in BLC.',
    },
    bt: {
      short: 'BT: ~16.0k DAG',
      val: 'Proves M_IMPRED loops',
      note: "First rung above bare Lean 4 & Rocq 9's unconditional Gödel ceiling.",
    },
    model: 'OmegaInaccModel (core/lean/ExtSpec.lean & ExtSpec.v)',
    cut: '[Lean 4 + κ_ω, Rocq 9 + κ_ω]',
    status: 'Erased lem_witness + SetUniv(k) sealed; relative soundness modulo κ_ω.',
  },
  {
    rank: 8.5,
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
      short: 'BB ≤ 643 (ZFC-level)',
      val: 'Bare prover horizon (~643 TM)',
      note: 'Both provers sit at ZFC + ω inaccessibles; neither can settle M_ZFC.',
    },
    bblam: {
      short: 'BLC: ~1.6k–2k bits',
      val: 'Proves all System Fω BLC terms',
      note: 'Certifies every computational tier below without axioms.',
    },
    bt: {
      short: 'Certifies 15.4k core',
      val: 'Certifies H_FULL..H_IMPRED',
      note: "Both provers independently check Disp's compiled tree-calculus kernels.",
    },
    model: 'Root Trust Anchors (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Dual independent external trust roots — checked by ./core/verify_ext.sh --strict.',
  },
  {
    rank: 8,
    id: 'H_IMPRED',
    band: 'comp',
    bandLabel: 'Computational Apex',
    nick: 'Polymorphic self-referential claims',
    handler: '+ h_impred',
    equiv: ['System Fω', 'Z₂ (2nd-order arith.)', 'CoC Prop'],
    unlockShort: 'System F/Fω halting · Friedman SCG(13)',
    unlockDesc:
      "Proves every polymorphic System F / Fω program terminates, and settles Friedman's Subcubic Graph game SCG(13).",
    blindShort: 'Classical LEM · M_IMPRED (Z₂)',
    blindDesc: 'Still constructive (no Excluded Middle) and blind to its own Z₂-level bug-hunter.',
    geometry:
      'Impredicative IProp: a claim can quantify over ALL claims including itself, kept safe by proof erasure. Reduces directly into bare Lean 4 & Rocq 9 Prop.',
    bb: {
      short: 'BB ≲ ~300–500 (Z₂ est.)',
      val: 'Beats SCG(13); below BB(643)',
      note: "Stronger than any predicative system; strictly below ZFC's 643-state wall.",
    },
    bblam: {
      short: 'All System Fω BLC terms',
      val: 'Proves Fω strong normalization',
      note: 'Every well-typed polymorphic lambda term is provably terminating here.',
    },
    bt: {
      short: 'BT: ~15.8k DAG (0 ax)',
      val: 'Apex bare-verified disp tier',
      note: 'Highest disp tier proved unconditionally sound in bare Lean 4 & Rocq 9.',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Apex computational tier! Unconditional soundness in ExtProofs.lean & ExtProofs.v.',
  },
  {
    rank: 7,
    id: 'H_PI3',
    band: 'comp',
    bandLabel: 'Computational Ext',
    nick: 'Game-reflecting clock factories',
    handler: '+ h_pi3',
    equiv: ['KP + Π₃-Ref', 'Rathjen weakly-compact'],
    unlockShort: 'Rathjen Π₃ games · M_MAHLO loops',
    unlockDesc:
      "Proves Rathjen's Π₃-collapsing ordinal games terminate and proves predicative Mahlo (H_MAHLO) consistent.",
    blindShort: 'System Fω halting · Impredicative Z₂',
    blindDesc: 'Top landmark of pure predicative proof theory — still below impredicative System Fω.',
    geometry:
      'Constructive weakly-compact reflection: reflects ∀∃∀ properties of universes down to a smaller sub-universe.',
    bb: {
      short: 'BB: past KPM / Mahlo',
      val: 'Proves M_MAHLO TMs loop',
      note: 'Top predicative halting ceiling; strictly below Z₂ / System Fω.',
    },
    bblam: {
      short: 'BLC: past KPM terms',
      val: 'Beats λ-Mahlo',
      note: 'Certifies predicative Mahlo BLC evaluators.',
    },
    bt: {
      short: 'BT: ~15.7k DAG (0 ax)',
      val: 'Proves M_MAHLO loops',
      note: 'Unconditionally verified in bare Lean 4 & Rocq 9.',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Unconditional soundness proved in Lean 4 & Rocq 9 (sealed closure).',
  },
  {
    rank: 6,
    id: 'H_MAHLO',
    band: 'comp',
    bandLabel: 'Computational Ext',
    nick: 'Fixed-point clock factories',
    handler: '+ h_mahlo',
    equiv: ['KPM', 'Setzer Predicative Mahlo'],
    unlockShort: 'Operator-closed Hydras · M_SUPER loops',
    unlockDesc:
      'For any universe-building function F : Mahlo → Mahlo, reflects a smaller sub-universe SubMahlo(F) closed under F.',
    blindShort: 'Π₃-reflection · System F',
    blindDesc: 'Reflects single-step universe operators, not full Π₃ search-and-response games.',
    geometry:
      'Predicative Mahlo reflection: every universe-upgrading operator F has a smaller fixed-point universe inside Mahlo.',
    bb: {
      short: 'BB: past MLS / Γ₀+',
      val: 'Proves M_SUPER TMs loop',
      note: 'Constructive Mahlo ceiling; far above TREE(3) and Buchholz Hydra.',
    },
    bblam: {
      short: 'BLC: past MLS terms',
      val: 'Beats λ-Super',
      note: 'Certifies super-universe BLC interpreters.',
    },
    bt: {
      short: 'BT: ~15.6k DAG (0 ax)',
      val: 'Proves M_SUPER loops',
      note: 'Unconditionally verified in bare Lean 4 & Rocq 9.',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Unconditional soundness proved in Lean 4 & Rocq 9 (sealed SubMahlo closure).',
  },
  {
    rank: 5,
    id: 'H_SUPER',
    band: 'comp',
    bandLabel: 'Computational Ext',
    nick: 'On-the-fly clock factories',
    handler: '+ h_super',
    equiv: ['MLS (> Γ₀)', 'Palmgren Super-Universe'],
    unlockShort: 'Rule-rewriting Hydras · M_FULL loops',
    unlockDesc:
      "Adds SubUniv(A, B) to spin up fresh universes dynamically — first rung that proves disp's entire H_FULL core sound.",
    blindShort: 'Mahlo fixed-point reflection',
    blindDesc: 'Builds new universes dynamically, but cannot reflect arbitrary Mahlo operators F : U → U.',
    geometry:
      "A universe closed under a universe-formation operator SubUniv(A, B) — packaging all of H_FULL's Hydra clocks into a reusable factory.",
    bb: {
      short: 'BB: solves M_FULL',
      val: 'First rung above MLTT_W',
      note: 'Proves MLTT_W bug-hunter Turing machines loop forever.',
    },
    bblam: {
      short: 'BLC: solves λ-MLTT_W',
      val: 'Certifies H_FULL interpreter',
      note: 'Proves a total BLC interpreter for H_FULL halts.',
    },
    bt: {
      short: 'Solves 15,394-node core',
      val: 'Proves H_FULL core sound!',
      note: "Certifies disp's 15,394-DAG-node production kernel never proves Empty.",
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (0 extra axioms)',
    cut: '[Lean 4, Rocq 9]',
    status: 'Unconditional soundness proved in Lean 4 & Rocq 9 (sealed SubUniv closure).',
  },
  {
    rank: 4,
    id: 'H_FULL',
    band: 'core',
    bandLabel: 'Pinned Core · Daily Workhorse',
    workhorse: true,
    nick: 'Hydra clocks (W-types)',
    handler: '+ h_w',
    equiv: ['MLTT_W', 'check_module_eff', 'disp-kernel:<sha>', '≃ ID_<ω'],
    unlockShort: 'Goodstein · Hydra · TREE(3) · Buchholz',
    unlockDesc:
      "Proves Goodstein's sequence, Kirby–Paris Hydra, Kruskal's TREE(3), and Buchholz's labeled Hydra all halt — plus all of H_IND sound.",
    blindShort: 'M_FULL (own 15,394-node core)',
    blindDesc:
      'By Gödel 2, blind to its own 15,394-DAG-node kernel consistency and rule-rewriting super-Hydras.',
    geometry:
      'Infinitely-branching well-founded W-trees with structural unpacking (WOp.Unpack / WOp.App): lets countdown clocks survive wild intermediate explosions.',
    bb: {
      short: 'BB: far past TREE(3)',
      val: 'Certifies TREE(3) & Buchholz',
      note: 'Proves halting of programs dwarfing Ackermann & PA; blind to MLTT_W bug-hunter.',
    },
    bblam: {
      short: 'All MLTT_W BLC terms',
      val: 'BLC Hydra & Kruskal engines',
      note: 'Proves halting for all MLTT_W-typable lambda terms.',
    },
    bt: {
      short: 'BT ≤ 15,394 DAG nodes',
      val: 'Measured core size: 15,394 DAG',
      note: 'Exact un-golfed DAG count from core/kernel.lock.json; Bonsai(n) dwarfs TREE(3).',
    },
    model: 'Unconditional → Lean 4 & Rocq 9 (core/lean/Spec.lean:check_eff_sound)',
    cut: '[Lean 4, Rocq 9]',
    status: 'LIVE PRODUCTION CORE in core/kernel.disp — full W-type eliminator verified in Lean 4 & Rocq 9.',
  },
  {
    rank: 3,
    id: 'H_IND',
    band: 'core',
    bandLabel: 'Pinned Core',
    nick: 'Normal structural recursion',
    handler: '+ h_ind',
    equiv: ['PA (Peano Arith.)', 'HAω', 'Gödel System T (ε₀)'],
    unlockShort: 'add, sort, compilers, Ackermann(m, n)',
    unlockDesc:
      "All everyday recursion plus Ackermann's function via higher-order fix — equivalent in halting power to Peano Arithmetic (ordinal ε₀).",
    blindShort: 'Goodstein · Hydra · TREE(3)',
    blindDesc:
      'Finite-tree countdowns stall at ε₀: tiny Hydra and Goodstein programs outrun every PA / System T function.',
    geometry:
      'Strict syntactic tree-subterm descent: every recursive call peels off at least one constructor, guaranteeing termination on finite trees.',
    bb: {
      short: 'BB ≲ ~20–200 (PA est.)',
      val: 'Blind at PA horizon (~tens–200)',
      note: 'Proves Ackermann halts; golfed PA/Goodstein/Hydra TMs break it in ~tens to ~185 states.',
    },
    bblam: {
      short: 'All System T BLC terms',
      val: 'Higher-order prim. rec. λ',
      note: 'Certifies every fixed-order structurally recursive BLC term.',
    },
    bt: {
      short: 'BT: tiny tree Hydra',
      val: 'Breaks on small tree Hydra',
      note: 'A compact tree-calculus Hydra halts, yet H_IND can never prove it.',
    },
    model: 'Unconditional → H_FULL → Lean 4 & Rocq 9',
    cut: '[Lean 4, Rocq 9]',
    status: 'LIVE in core/kernel.disp — guarded structural fixpoint induction.',
  },
  {
    rank: 2,
    id: 'H_BASE',
    band: 'core',
    bandLabel: 'Pinned Core',
    nick: 'Loop-free functions & types',
    handler: '+ h_pi + h_univ',
    equiv: ['Dep. λ-calc + Type_k (no fix)'],
    unlockShort: 'Higher-order fn & Type_k (no loops)',
    unlockDesc:
      'Dependent functions (Pi) and cumulative finite universes Type_0 : Type_1 : ... — every program halts because recursion is absent.',
    blindShort: 'add(m, n) · any loop over Nat',
    blindDesc: 'Cannot express or prove termination of basic loops like addition or list traversal.',
    geometry:
      'Acyclic call graphs + stratified universes: termination holds statically without any countdown measure.',
    bb: {
      short: 'BB ≤ 3–4 (no loops)',
      val: 'Fails on any looping TM',
      note: 'Cannot prove a 3-state looping counter halts universally.',
    },
    bblam: {
      short: 'Loop-free typed λ',
      val: 'No fixpoint combinators',
      note: 'Only strongly normalizing non-recursive lambda terms.',
    },
    bt: {
      short: 'Bounded-depth trees',
      val: 'No recursive combinators',
      note: 'Only finite non-recursive tree reductions.',
    },
    model: 'Unconditional → H_FULL → Lean 4 & Rocq 9',
    cut: '[Lean 4, Rocq 9]',
    status: 'LIVE in core/kernel.disp — Pi + cumulative universes.',
  },
  {
    rank: 1,
    id: 'H_PURE',
    band: 'core',
    bandLabel: 'Pinned Core',
    nick: 'Concrete tree calculator',
    handler: 'h_pure only',
    equiv: ['QF Trees', 'C_equiv_a ⇄ C_equiv_b (mutual sim)'],
    unlockShort: 'Concrete checks (2 + 2 = 4, pairs, Eq)',
    unlockDesc:
      'Verifies concrete tree evaluation, equality, Sigma pairs, and decidable ground predicates — includes mutual-simulation capsules.',
    blindShort: 'Any ∀x claim · any function type',
    blindDesc: 'Cannot quantify over arbitrary inputs or check a function body symbolically.',
    geometry:
      'Direct concrete replay of a finite evaluation trace — the minimal zero-search base handler.',
    bb: {
      short: 'Single trace only',
      val: 'Ground halting traces only',
      note: 'Can replay a single halting machine run, never a universal halting claim.',
    },
    bblam: {
      short: 'Ground β-normal forms',
      val: 'Single closed term eval',
      note: 'Reduces one concrete BLC term to normal form.',
    },
    bt: {
      short: 'Single BT trace',
      val: 'Single concrete tree run',
      note: 'Replays one concrete halting tree evaluation.',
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
    why: 'Needs structural recursion (h_ind). Loop-free H_BASE cannot prove a general loop over Nat.',
  },
  {
    id: 'ack',
    label: 'Ackermann(m, n)',
    unlocksAt: 3,
    why: 'Outgrows first-order primitive recursion, but higher-order structural recursion in H_IND (≅ System T / PA) certifies it.',
  },
  {
    id: 'goodstein',
    label: 'Goodstein / Hydra',
    unlocksAt: 4,
    why: "Numbers explode past every PA / H_IND function before hitting 0. H_FULL's W-types provide the Hydra countdown clock.",
  },
  {
    id: 'tree3',
    label: 'TREE(3)',
    unlocksAt: 4,
    why: 'Labeled Kruskal tree-embedding needs transfinite induction past ε₀ — unlocked by H_FULL (≅ MLTT_W).',
  },
  {
    id: 'm_full',
    label: 'M_FULL (15.4k DAG)',
    unlocksAt: 5,
    why: "Bug-hunter for disp's 15,394-node H_FULL core. By Gödel 2, H_FULL is blind to it; H_SUPER is the first tier above it.",
  },
  {
    id: 'sysf',
    label: 'System F Halting',
    unlocksAt: 8,
    why: 'Proving every polymorphic System F / Fω term halts needs impredicative IProp (H_IMPRED) — verified with 0 extra axioms in bare Lean 4 & Rocq 9.',
  },
  {
    id: 'bb643',
    label: 'BB(643) / M_ZFC',
    unlocksAt: 10,
    why: "Ridenour's 643-state ZFC bug-hunter is independent of H_CLASSICAL (and bare Lean 4 / Rocq 9). H_TG (Grothendieck universes) proves it loops forever.",
  },
  {
    id: 'srp',
    label: 'Friedman SRP (5372)',
    unlocksAt: 12,
    why: "Yedidia–Aaronson's 5,372-state Turing machine for Friedman's Stationary Ramsey Property sits between Mahlo and Measurable — settled at H_MEAS.",
  },
  {
    id: 'pd',
    label: 'Proj. Determinacy',
    unlocksAt: 13,
    why: 'Winning strategies for all projective infinite two-player games — provably requires Woodin cardinals (H_WOODIN).',
  },
]
