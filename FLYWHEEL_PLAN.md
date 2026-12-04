# Flywheel Plan: From LLM-Assisted Optimization to a Self-Improving Compressor

> Proposal for Track F (post PR [#91](https://github.com/libdither/disp/pull/91) and PR [#94](https://github.com/libdither/disp/pull/94)).  
> Status: design proposal — supersedes ad-hoc search heuristics with a unified, evolvable optimizer architecture aimed at weaning off external LLMs cleanly.

---

## 1. The Goal in One Picture

Disp's endgame ([`GOALS.md`](GOALS.md)) is a **self-improving program optimizer**: hand it a specification (a type combined with a cost function, expressed as a single tree `Loss := Tree -> Score`), and it returns a verified, fast program — and when handed its own meta-loss (`MetaLoss : Loss`), it improves itself.

Today, we have a working proof-carrying optimization loop (`evaluators/wasm-eval/flywheel/`), but it still leans on two crutches:
1. A **hardcoded TypeScript cascade** (`RepSwap -> Egg -> Enum -> Claude`) with fixed budgets instead of balanced, prior-guided search.
2. An **external LLM** (`ClaudeWorker`) for crossing hard algorithmic cliffs, whose token cost and latency never shrink as Disp gets faster.

This plan replaces both crutches with one unifying idea: **crystallize expensive intelligence into cheap, verified, permanent Disp structure**.

```
  Bootstrap Teacher (external LLM — temporary)
    high hit rate, expensive, fuzzy (~20% rule leak rate) — crosses hard cliffs once
       │
       ▼
  Disp Kernel + Multi-Fidelity Tower (L_0 <= L_1 <= L_2 <= L_cert)
    100% sound ratchet — rejects bugs, proves wins, catches DAG blowups
       │
       ▼
  SearchOpt = (Library, Policy)   [one inspectable Disp Tree]
    - Library: verified views, Equiv swaps, fused templates, rewrite rules, fast checker views
    - Policy:  worker order, budgets, e-graph weights, VoI certification threshold
       │
       ▼
  Wake–Sleep Compressor + Local Prior Q(move | L) + MAP-Elites under MetaTower
    compresses wins into reusable rules/templates (MDL), trains a tiny local model on
    verified traces + synthetic dreams, and evolves (Library, Policy) on held-out tasks
```

**How we know it's working (the exit metric):** run the optimizer on **unseen held-out problems with the external LLM turned OFF**. The flywheel is real when each round of compression + dreaming pushes **0-LLM held-out solve rate up** and **average solution description length (bits) down** — driving external LLM fallback rate toward zero.

---

## 2. Core Mental Model & Principled Foundations

### 2.1 One Tropical Spine (`Score`, `Loss`, `Optimizer`, `MetaLoss`)
Everything stays inside the tropical min-plus semiring already checked in [`lib/search/scorer.disp`](lib/search/scorer.disp):
- `Score : Type := Option(Nat)` where `None = +∞` (invalid/unsound) and `Some(c)` is valid at cost `c` (`⊕ = min`, `⊗ = +`, `None` absorbs).
- `Loss : Type := Tree -> Score` (named `Scorer` in `lib/search/scorer.disp`).
- `Optimizer : Type := Loss -> Tree`.

Why `Loss -> Tree` is intentionally unconstrained by types: you cannot require `{L : Loss} -> Refine(Tree, {x} => Score.is_ok(L(x)))` in general because some losses are unsatisfiable (`{_} => None`) or undecidable. `Loss -> Tree` fixes only the interface; **quality lives in `MetaLoss`**, which has the exact same type `Loss` (`Tree -> Score`):

```
MetaLoss(opt) = λ · size(opt) + Σ_i ( search_spend_i + w_i · L_i(answer_i) )
```

Any invalid output on any problem `L_i` returns `None (+∞)` and absorbs the entire `MetaLoss` to `+∞`. Because `MetaLoss : Loss`, an optimizer can be handed its own `MetaLoss` directly.

*Glass-box vs. black-box note:* an opaque `Loss` (`Tree -> Score`) can only be *called*. Because Disp programs are trees, the real optimizer receives the **tree (syntax/code)** of `L` (glass-box inspection) alongside the ability to run it.

### 2.2 Why `Library` Belongs *Inside* `Optimizer`
Right now, the codebase splits the optimizer into:
- Search control (`workers.ts`, `meta-opt.ts`), and
- Accumulated knowledge (`Library` in `lib/search/refine.disp`, `RefinementStore`, `rules.json`, `library.json`).

Folding `Library` inside `Optimizer` (`SearchOpt = { lib : Library; policy : Policy }`) collapses that split:
1. Adding a certified rewrite rule, an `Equiv` representation swap, or a faster checker view literally produces a **new `Optimizer`**.
2. The distinction between **prior knowledge** and **status quo** becomes crisp:
   - `opt.lib` = the optimizer's *internal knowledge* (rules, templates, checker accelerators).
   - `status_quo` = the target codebase/implementation passed *into* `Loss` (e.g. `Scorer.of_guard(path_guard(T), old_impl, cost)`).
3. **Self-application** is simply passing `opt` itself as `old_impl`: the optimizer can simultaneously simplify its policy, compress its rule library, and compile its own hot checker helpers.

### 2.3 Three Principled Mechanisms That Replace the External LLM
Rather than blindly calling `LLM(MetaLoss)` and throwing compute at raw tree evolution, program synthesis gives three concrete, well-tested mechanisms that turn a temporary LLM teacher into an autonomous local compressor:

1. **Wake–Sleep Library Compression & Dreaming** ([DreamCoder, p.1](https://arxiv.org/pdf/2006.08381#page=1)):
   - *Wake:* solve real targets under the current `(Library, Policy)`.
   - *Sleep — Symbolic Compression:* extract reusable rules and templates by maximizing Minimum Description Length (MDL) compression utility — top-down branch-and-bound ([Stitch, p.1](https://arxiv.org/pdf/2211.16605#page=1), [p.3](https://arxiv.org/pdf/2211.16605#page=3)) and anti-unification directly over e-graphs modulo rewriting ([babble, p.2](https://arxiv.org/pdf/2212.04596#page=2)). Admit an abstraction *only* if `size(new_lib) + Σ size(compressed_solutions)` strictly shrinks **and** it is actually reused across multiple tasks — avoiding the "single-use library" illusion documented in [Library Learning Doesn't, p.1](https://arxiv.org/pdf/2410.20274#page=1) and the retrospective-overfitting trap in [Prospective Compression, p.1](https://arxiv.org/pdf/2605.09985#page=1). For LLM prompts during the bootstrap phase, keep human-readable AutoDoc names/descriptions ([LILO, p.1–2](https://arxiv.org/pdf/2310.19791#page=1)).
   - *Sleep — Dreaming:* sample synthetic tasks directly from the current `Library` (random pipelines, mutated specs) and train a **tiny local recognition model `Q(move | L)`** (running in <1 ms locally) to predict which rules, representations, and templates solve a given `Loss` tree.

2. **Levin-Style Optimal Search Ordering** ([Levin tree search, p.4](https://arxiv.org/pdf/1811.10928#page=4); [OOPS, p.5](https://arxiv.org/pdf/cs/0207097#page=5); [Lattimore & Hutter, p.1](https://arxiv.org/pdf/1111.3846#page=1)):
   - Given *any* prior probability `P(move | L)` (from library frequencies + local model `Q`) and measured evaluation time `t(move)`, the provably balanced order tries candidates by ascending **`t(move) / P(move | L)`**.
   - Ultra-cheap moves (`egg`, small rewrites) run early even at modest probability; expensive moves (multi-op synthesis, kernel certification) run only when `P(move | L)` is high enough to justify `t(move)`.
   - As compression shortens solutions (raising `P`), search speeds up exponentially with zero manual retuning.

3. **Quality-Diversity Evolution under a `MetaTower`** ([MAP-Elites, p.1](https://arxiv.org/pdf/1504.04909#page=1)):
   - Single-incumbent hill climbing (`best_of`) kills stepping stones (e.g., adding a `BinNat` representation before fusion pays it back).
   - Keeping a small **3 × 3 elite grid** over `(optimizer size bucket) × (spend budget bucket)` keeps compact 0-token optimizers and heavy LLM-assisted optimizers alive side by side — and lets **crossover** copy rules discovered in a heavy cell directly into a compact 0-token cell.

---

## 3. Main Design

### 3.1 Evolvable `SearchOpt` in Disp (`lib/search/meta.disp`)
Built directly on existing types in [`lib/search/scorer.disp`](lib/search/scorer.disp) and [`lib/search/refine.disp`](lib/search/refine.disp):

```disp
open use "../kernel/prelude.disp"
open use "../nat.disp"
open use "../option.disp"
open use "scorer.disp"
open use "refine.disp"

/// Weighted prior over library objectives (hotness weights from real profiling)
Prior : Type := List(Pair(Nat, Objective))

/// Search policy knobs (safe to mutate freely: soundness is enforced by the kernel/Scorer)
export Record.new("Policy") {
	/// Ordered worker/move families (e.g. ["rep-swap", "egg", "enum", "fusion", "local-prior"])
	worker_order : List(Tree)
	/// Per-worker step/proposal caps: List(Pair(worker_name, cap))
	budgets : List(Pair(Tree, Nat))
	/// Value-of-Information gate: pay kernel certification only when N * (B - L_1) >= cert_min_gain
	cert_min_gain : Nat
	/// E-graph extraction weights: List(Pair(op_name, weight))
	egraph_weights : List(Pair(Tree, Nat))
	/// Node cap on adversarial shared-DAG stress probes at L_1
	dag_probe_limit : Nat
	/// Whether e-graph saturation uses only kernel-certified rewrite rules
	certified_only : Bool
}

/// Self-contained optimizer: internal knowledge `Library` + search `Policy`
export Record.new("SearchOpt") {
	lib : Library
	policy : Policy
}

/// Node count of any Disp tree (MDL / anti-memorization regularizer)
rec tree_size : {x : Tree} -> Nat :=>
	triage(1, {c} => succ(tree_size(c)), {l, r} => succ(Nat.add(tree_size(l), tree_size(r))), x)

/// Expected library cost under a weighted `Prior` (None = +inf if any objective fails)
rec prior_score : {prior : Prior, lib : Library} -> Score :=>
	if (prior.is_nil) { Score.ok(0) }
	else {
		let (w, obj) := prior.head
		Score.add(Score.scale(w, obj(lib)), prior_score(prior.tail, lib))
	}

/// One level of a MetaTower: size penalty + weighted sum of (search spend + solution score)
meta_level : {
	eval : Evaluator(Scorer),
	size_weight : Nat,
	cases : List(Case(Scorer))
} -> Scorer :=> {opt} =>
	Score.add(
		Score.ok(Nat.mul(size_weight, tree_size(opt))),
		Scorer.on(eval, cases)(opt))
```

Notice that `meta_level` returns a `Scorer`, so a stack `[L_meta_0, L_meta_1, L_meta_2]` plugs straight into `Scorer.staged` ([`lib/search/scorer.disp`](lib/search/scorer.disp#L102)) with exact lower-bound pruning (`Below(L_meta_0, L_meta_1)` holds automatically whenever `L_meta_1` appends additional cases to `L_meta_0`).

### 3.2 Anti-Overfitting `MetaTower`
A static training suite invites lookup-table memorization (as already demonstrated by `{L} => 1` beating `Optimizer.best_of([3, 1])` in [`lib/search/scorer.test.disp`](lib/search/scorer.test.disp#L115)). The `MetaTower` defeats memorization with three monotonic levels:

| Level | Budget | Contents | What it prunes |
|---|---|---|---|
| **`L_meta_0`** (smoke) | ~20–50 ms | `λ · tree_size(opt)` + 2 tiny targets (1 `Nat` repr, 1 list/tree) | Broken policies, bloated lookup tables, oversized budgets |
| **`L_meta_1`** (generalize + DAG stress) | ~0.2–1.0 s | **`L_meta_0`** + 6–10 **held-out / procedurally generated** `Scorer`s (random multi-op `UnboxedNatExpr` pipelines, rotated unseen `lib/` defs) + **1 shared-DAG stress case** | Memorization (unseen split), unmemoized DAG blowups (like `raw_occurs`), bad worker order |
| **`L_meta_2`** (compounding + cert) | ~5–15 s | **`L_meta_1`** + **2-round compounding** (round-1 distilled rules/views carry into round 2) + strict kernel certification (`strictKernel: true`) | Optimizers that don't actually compound (`G_k <= 1`) or emit uncertifiable views |

Hotness weights `w_i` come from real `profileReport()` counts — **including `T_0` and `T_1` checker steps** — so checker-accelerating views (like `advance_ev` and `seed_engine`) earn proportionally huge weight in `MetaLoss`.

### 3.3 Asynchronous Multi-Fidelity Tower + Levin Scheduler
Today, `evalTower` evaluates one candidate straight up `L_0 -> L_1 -> L_cert` before moving on, and `runCascade` runs workers in a fixed order with hardcoded budgets. Replace this with:

1. **Unified Levin priority queue** over moves `m = (target i, worker/rule/repr w)`:
   $$\text{priority}(m) = \frac{t(m)}{N_i \cdot P(m \mid L_i) \cdot \mathbb{E}[\Delta T_m]}$$
   (lowest cost per unit expected corpus-time saved runs next).
   - `t(m)`: rolling measured wall-ms (+ token-equivalent ms for optional teacher calls).
   - `P(m | L_i)`: starts from empirical Beta posterior by `(arity, typeSig, repr)` + library frequency, then upgraded by the local recognition model `Q(m | L_i)`.
   - `N_i`: real profiler call/step count from `profileReport()`.

2. **Asynchronous promotion with Value-of-Information (VoI) certification gating:**
   - Keep partially evaluated candidates queued at each tower level `L_0`, `L_1`, `L_2`, `L_cert`.
   - Never run expensive kernel certification (`C_ver`) on every intermediate improvement: let cheap `L_0`/`L_1` + `egg` polish converge to a local plateau first, then promote the frontier winner to `L_cert` *only* when:
     $$N_i \cdot \bigl(B_{\text{cert}} - L_1(x)\bigr) > C_{\text{ver}}$$
   - Hard stop per target once the upper confidence bound on return-per-second drops below `1.0`.

### 3.4 Wake–Sleep Compressor & Tiny Local Prior
- **Sleep-Abstraction (0 LLM, deterministic):**
  1. Collect all verified Wasm-0/1 and Disp winners across the corpus.
  2. Insert them into the existing Rust `egg 0.11` e-graph (`evaluators/wasm-eval/crate/src/wasm/egraph.rs`).
  3. Run babble-style **e-graph anti-unification** to propose candidate rewrite rules and `UnboxedNatExpr` / `WTFunc` loop templates.
  4. Score each candidate by **Stitch MDL utility**:
     $$\Delta \text{bits}(a) = \text{size}(\text{corpus}) - \bigl(\text{size}(a) + \text{size}(\text{corpus} \mathbin{\Vert} a)\bigr)$$
  5. **Strict admission gates:**
     - **Soundness:** Enumo fuzzing (`validateRule`, 1,000+ inputs including adversarial DAGs) followed by Disp kernel certification (`certifyRulesWithKernel`) where a theorem applies.
     - **Reuse gate:** must fire on **≥ 2 distinct targets** (and survive held-out `L_meta_1` evaluation), preventing single-use library bloat.

- **Sleep-Dreaming (synthetic curriculum + tiny local model):**
  1. Generate synthetic `Loss` tasks directly from the current `Library`: random depth-2..4 `UnboxedNatExpr` DAGs, random list `map`/`filter`/`flatten` pipelines, and mutated `lib/` specs.
  2. Log `(AST features of L, winning move sequence / rules used)` from both Wake solutions and Dream solutions.
  3. Train a **tiny local recognition model `Q(move | L)`**:
     - *v1 (zero ML dependencies):* fast logistic/gradient-boosted linear scorer over ~30 structural tree/type features (arity, recursion shape, `Nat`/`List`/`Bool` signature, op histogram, DAG sharing ratio) running in ~50 µs in TypeScript/Rust.
     - *v2 (once dataset > 2,000 verified traces):* small local MLP/GNN (~1M–10M params, ONNX or Rust `candle`) over Disp AST embeddings running in <1 ms locally.

### 3.5 3 × 3 MAP-Elites Evolutionary Loop
Maintain a 9-cell grid indexed by `(size_bucket: small / med / large) × (spend_bucket: 0-token-fast / medium / teacher-heavy)`:

- **Cheap mutations (0 tokens, <1 ms):**
  - *Policy:* perturb a budget (±30%), swap two entries in `worker_order`, adjust `cert_min_gain` or an `egraph_weights` entry, toggle `certified_only`.
  - *Library prune:* drop one rule/view from `opt.lib` (wins immediately whenever `λ · size` saved beats any lost speedup).
  - *Cross-cell graft (crossover):* copy a verified rule/template discovered in a heavy cell (`teacher-heavy`) into a fast cell (`0-token-fast`) — this is the literal mechanism by which temporary LLM discoveries migrate into the 0-token optimizer.
- **Plateau-triggered structural mutations (optional `--llm` teacher):**
  - Only when no grid cell improves for `K` generations, feed the best elite + its worst held-out failure to `ClaudeWorker` to propose a new rewrite rule or representation template, scored through the exact same `MetaTower`.
- **Self-play curriculum bump:**
  - When a `0-token-fast` elite solves >90% of `L_meta_1`, increment generator depth/arity and rotate in harder held-out `lib/` targets.

---

## 4. Current Repo State vs. What Is Needed

### 4.1 Already Built & Verified (Tracks A–E)
| Layer | Status | Where it lives |
|---|---|---|
| Verified kernel + cubical `Kan.coe` (`Record`, `Pi`, `Sigma`, `Path`, `ADT`) + `T_0 → T_0.5 → T_1` soundness chain | **Landed** | `seed/`, `lib/kernel/`, `lib/ext/cubical.disp` |
| Tropical `Score`, `Scorer`, `Evaluator`, `Optimizer`, `Below`, `Scorer.staged` | **Landed** | `lib/search/scorer.disp` |
| Proof-carrying `View`, `Entry`, `Library`, `Objective`, `Refinement`, arbitrary n-stage `View.compose_stage` | **Landed** | `lib/search/refine.disp` |
| Kernel-checked representation swaps (`DiffList`, `SnocList`, `BinNat`, cubical `Kan.coe` transport) | **Landed** | `lib/search/repr_{difflist,binnat,cubical}.disp` |
| Wasm-0/1 graded interpreter, Cranelift JIT, `.wasm`/V8 emitter, Rust `egg 0.11` e-graph, `WTModule` + `Call` + `TApply` | **Landed** | `evaluators/wasm-eval/crate/src/wasm/` |
| Kernel-certified guarded `Nat <-> U64` views (all 11 ops, isolated cert harness, `strictKernel: true` auto-install) | **Landed** | `lib/wasm/{eval,morphism,proofs}.disp`, `evaluators/wasm-eval/flywheel/representations.ts` |
| Unboxed `U64` multi-op DAG fusion (`compileUnboxedNatPipeline`, >50× fewer ops vs per-op round-trips) | **Landed** | `evaluators/wasm-eval/flywheel/representations.ts` |
| Content-addressed `RefinementStore` (`RepresentationInfo`, Pareto frontier, multi-objective selection) | **Landed** | `src/opt/store.ts` |
| `T_0` + `T_1` checker acceleration (`advance_ev`, `seed_engine` `WTModule`, `app_lookup`, `app_put`, `ext_get`, `ext_put`) | **Landed** | `evaluators/wasm-eval/flywheel/{kernel-opt,checker-opt}.ts` |
| Bridge 4 workers (`RepSwap`, `Egg`, `EnumLibrary`, `Claude`), Enumo rule validator, disp-native `meta_score` bridge | **Landed** | `evaluators/wasm-eval/flywheel/{workers,distill,disp-loss,meta-opt}.ts` |

### 4.2 Concrete Gaps Needed to Reach the Design (7 Items)

1. **Memo-aware morphism dispatch in `wasm-eval` (substrate fix):**
   - *Why:* Track D proved that intercepting a branching recursive DAG walker (`raw_occurs`) with an unmemoized `WTFunc` bypasses Disp's per-node `(f, x)` apply memo table, turning `O(|DAG|)` into `O(2^depth)` on shared closures.
   - *Fix:* In `evaluators/wasm-eval/crate/src/wasm/morphism.rs` and `eval.rs`, either consult/populate the apply memo table around morphism calls for recursive tree walkers, or allow a morphism to mark itself `memoize: true`.

2. **Constant-pool handles in `WTFunc`/`WTModule` (substrate fix):**
   - *Why:* Track D measured `ext_get`/`ext_put` at 67–124 ns (0 constant trees) vs `app_lookup`/`app_put` at 1,390–1,975 ns because every call rebuilds `"Found"`, `"Nothing"`, or `defer_handler` from scratch.
   - *Fix:* Add a read-only `const_trees: Vec<u32>` handle table (encoded alongside `WTFunc`/`WTModule` or passed at registration) with a `WInstr::TConst(idx)` op. Cuts `app_lookup`/`app_put` by ~10–15× and removes ~1,400 instructions of DAG reconstruction.

3. **First-order Disp-to-`WTModule` auto-compiler:**
   - *Why:* `checker-opt.ts` hand-wrote 1,800 lines of Wasm AST in TypeScript. For the optimizer to optimize *arbitrary* hot Disp functions (including its own code and new checkers), it needs an automatic compiler from the pure first-order Disp fragment (`if`, `triage`, `==`, `pair`, `rec`/tail-calls, small constants via `TConst`) straight to `WTModule`.
   - *Payoff:* Turns every hot first-order Disp function into a zero-effort baseline candidate for `egg` polish and `RefinementStore`.

4. **Disp-side `SearchOpt` + `MetaTower` (`lib/search/meta.disp`) + Procedural Held-Out Generator:**
   - Add `Policy`, `SearchOpt`, `Prior`, `tree_size`, `meta_level` in `lib/search/meta.disp` with pure-Disp self-referential tests in `lib/search/meta.test.disp`.
   - Add a deterministic procedural task generator (`UnboxedNatExpr` DAGs of depth 2–4, list pipelines, rotated unseen `lib/` targets, and an explicit depth-20 shared-DAG stress tree) with a strict **train / held-out split**.

5. **0-LLM MDL Symbolic Compressor (`compress.ts` + Rust e-graph anti-unifier):**
   - Implement e-graph anti-unification + Stitch MDL compression utility over verified Wasm-0/1 and Disp solutions.
   - Enforce **Enumo fuzzing + kernel cert + ≥2-target reuse gate** before admitting any rule/template into `SearchOpt.lib`.

6. **Levin Priority Queue + Asynchronous VoI-Gated Tower (`scheduler.ts`):**
   - Replace hardcoded sequential `runCascade` in `workers.ts` / `optimize-lib.ts` with a `cost / (N · P · E[ΔT])` priority queue and asynchronous `L_0 -> L_1 -> L_2 -> L_cert` promotion.
   - Gate `certifyU64ReprOpInKernel` / kernel rule certification behind `N · (B_cert - L_1) > C_ver`.

7. **3 × 3 MAP-Elites Evolution (`evolve.ts`) + Tiny Local Prior (`prior-model.ts`):**
   - Implement the 9-cell `(size, spend)` evolutionary loop over `SearchOpt = (Library, Policy)` with policy mutations, library pruning, cross-cell rule grafting, and opt-in `--llm` plateau mutations.
   - Train v1 local prior `Q(move | L)` (lightweight tree/type-feature scorer, <1 ms) from Wake solutions + Sleep dreams, and emit a **Weaning Report** (0-LLM held-out solve rate, reuse rate, MDL bits, LLM fallback rate).

---

## 5. Phased Roadmap & Falsifiable Exit Gates

Each phase is one focused PR with a measurable pass/fail gate before moving on:

| Phase | Scope | Exit Gate (must pass before next phase) |
|---|---|---|
| **F0 — Substrate unlocks** | Memo-aware morphism dispatch + `WInstr::TConst` handle pool + first-order Disp → `WTModule` auto-compiler | `raw_occurs` safe & fast on cold shared DAGs; `app_lookup`/`app_put` drop from ~1.5–2.0 µs to <250 ns; auto-compiled `ext_get`/`ext_put` match hand-written JIT speed within 1.2× |
| **F1 — `SearchOpt` + `MetaTower`** | `lib/search/meta.disp` (`Policy`, `SearchOpt`, `Prior`, `meta_level`), `meta.test.disp`, procedural held-out + shared-DAG benchmark generator | Lookup-table optimizer loses decisively on held-out `L_meta_1`; unmemoized DAG walker is caught automatically at `L_meta_1`; `L_meta_0` rejects bad policies in <50 ms |
| **F2 — 0-LLM MDL Compressor** | E-graph anti-unification + Stitch MDL scoring + Enumo/kernel check + ≥2-target reuse gate | **Key falsifier test:** compress 20 solved targets, turn LLM **OFF**, evaluate on 20 unseen targets — 0-LLM solve rate must strictly rise and compressed solution bits must strictly drop. *(If not, expand the abstraction language before scaling!)* |
| **F3 — Levin + Async VoI Tower** | `scheduler.ts` priority queue (`t / (N · P · E[ΔT])`) + deferred `L_cert` promotion | Strictly lower total `MetaLoss` (wall time + corpus cost) than fixed `runCascade` at equal or higher solve rate |
| **F4 — 3 × 3 MAP-Elites Evolution** | `evolve.ts` evolving `SearchOpt` from a deliberately noisy baseline (useless rules, untuned weights, bloated budgets) over 40+ generations | Evolution autonomously prunes noisy rules, tightens budgets, and beats hand-tuned `STRATEGIES.reprAware` on held-out `L_meta_1` (0 tokens) |
| **F5 — Dreaming + Local Prior & Weaning** | Synthetic task dreaming from `Library` + v1 local AST-feature model `Q(move | L)` + optional `--llm` teacher fallback tracking | Local model beats uniform/frequency prior on held-out Levin search speed; LLM fallback rate drops monotonically across Wake–Sleep rounds |

---

## 6. Key Failure Modes to Police

1. **Single-use library bloat:** Track *actual rule/template application count* on held-out targets (`reuse >= 2`); prune any entry whose `size` penalty exceeds its measured held-out savings.
2. **Proxy drift (`ops` / synthetic `jitNs` vs real workload wall time):** Always include at least one real `lib/` / checker workload and one shared-DAG stress probe in `L_meta_1`, calibrated against Cranelift wall-clock ns.
3. **Proof inflation (`C_ver` growing faster than `N · ΔT`):** Track `C_ver / total_spend` every round; prioritize checker-acceleration views (Phase F0 + Track D) and shared codec/lemma caching whenever `C_ver` crosses 30% of search spend.
4. **Premature scaling before F2 passes:** Do not invest in large neural models or heavy LLM budgets until F2 proves that 0-LLM symbolic compression measurably lifts unseen solve rate.
