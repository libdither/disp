# PR Review Rubric (`REVIEW_RUBRIC.md`)

Shared review standard for `disp` pull requests. Use this rubric for pre-merge agent reviews so every round is grounded in the same criteria, avoids heuristic whack-a-mole loops, and hands clean PRs off to CI/merge monitoring.

**Default reviewers:** Two independent model reviewers in parallel, grading the same commit against this rubric with fresh context.

**Approval bar:**
- Both reviewers score overall weighted **>= 9.0 / 10**
- Every category **>= 8.0 / 10** on both reviews
- **Zero Hard Fails** and **zero unresolved Caps**
- Required CI checks green on the reviewed commit

---

## 1. Trust Tiers (Proportional Review)

Classify every changed file before scoring. Review rigor must match the file's actual trust tier:

| Tier | What lives here | Review standard |
|---|---|---|
| **Tier 1 — TCB & Verification Anchors** | `core/kernel.disp`, `core/min_kernel.disp`, `core/sym_machine.disp`, `core/chk/`, `core/lean/{Semantics,Spec,MinSpec}.lean`, `core/rocq/{Semantics,Spec,MinSpec}.v`, `core/verify.sh`, `core/verify_min.sh`, `core/verify_ext.sh`, `core/export.py`, `core/export_witness.py`, `boot/disp-boot/` evaluator & lock checks | Zero tolerance for soundness holes, weakened specs, vacuity, or trust-boundary drift. |
| **Tier 2 — Machine-Checked Proofs & Verified Libraries** | `core/lean/*.lean`, `core/rocq/*.v`, checked `lib/**/*.disp` (`open use`d under `core/kernel.disp`) | Verify theorem statements match intent, zero extra axioms / `sorry` / `Admitted`, clean structure, reasonable compile time. |
| **Tier 3 — Untrusted Tooling, Search, Tactics & Docs** | `lib/prover/auto.disp`, `lib/prover/tactics.disp`, `scripts/`, benchmarks, docs, `website/` | Output is checked by Tier 1/2. Judge by real caller contracts, clarity, pedagogy (`PEDAGOGY_RUBRIC.md`), and speed — **never** apply TCB-level caps for synthetic malformed-input edge cases whose bad output would already be rejected by Tier 1/2. |

---

## 2. Weighted Categories (0–10 each)

Score scale: **10** = clean and minimal; **8** = solid with minor rough edges; **6** = works but has notable friction or avoidable complexity; **4** = broken contract, misleading claim, or brittle hack; **2** = fundamentally broken.

### 1. Soundness & Trust Boundary (weight 25)
- Tier 1/2 specifications mean what the PR claims (no vacuous judgments, missing formation premises, or silent scope narrowing).
- `core/verify.sh --strict`, `core/verify_min.sh --strict`, `core/verify_ext.sh --strict`, and `python core/chk/test.py` (whichever are touched) pass with zero `sorry`/`Admitted` and zero unapproved axioms.
- Lockfiles (`core/kernel.lock.json`, `core/min_kernel.lock.json`, `core/power_kernels.lock.json`, bootstrap root hashes) and trust-boundary disclosures are accurate and honest.

### 2. Correctness & Contract Fidelity (weight 20)
- Satisfies the PR's stated goals and existing documented caller contracts.
- Edge cases are handled by **clean data representation** (explicit tags/markers/invariants), not runtime guessing over ambiguous untyped trees.
- Negative/rejection controls prove bad inputs stay rejected.

### 3. Simplicity, Elegance & Minimalism (weight 20)
- Code is readable, self-explanatory, and proportionate to the problem (`AGENTS.md` goal: clean naive code first, proven `.opt.disp` overrides separately).
- **Actively penalize:** growing a small helper via stacked heuristics, duplicating large test matrices to paper over an ambiguous encoding, or bundling unrelated workstreams into one giant PR.

### 4. Verification, Tests & Reproducibility (weight 15)
- Tests cover the real behavior (including failure/rejection paths) without retries, sleeps, skips, or flaky timing assumptions.
- Commands, proof counts, and benchmark claims in the PR description match the exact reviewed commit and can be reproduced locally.

### 5. Performance & Resource Discipline (weight 10)
- Comparable measurements reported when touching hot paths (`scripts/perf.py`, `scripts/bench-kernel.py`, `scripts/bench-layer2-checker.py`, Lean/Rocq compile times, peak RSS).
- No unmotivated slowdown in the core test suite, proof search, or Lean/Rocq verification times.

### 6. Hygiene, Scope & Repo Consistency (weight 10)
- Single coherent PR scope; strict lint and public-repo sweep pass (zero personal paths, tokens, or machine-local artifacts).
- Docs/plans/snapshots affected by the PR are updated without leaving stale claims, dead file paths, or brittle hardcoded LOC counts behind (moving modules or changing keywords/kernel ops updates `README.md`, `SYNTAX.typ`, `TYPE_SYSTEM.typ`, `/learn/`, and `curriculum.ts` in the same PR).
- **Pedagogy (for docs, Learn, homepage, or curriculum PRs):** Follow [`PEDAGOGY_RUBRIC.md`](PEDAGOGY_RUBRIC.md) (active Research-Stage Bar) — teach user-facing behavior and concrete examples *before* compiler/kernel internals (push internal ops/rows into `<Deep>` or specs), label archived/simulated metrics inline, and keep notation and idioms consistent across surfaces.

---

## 3. Hard Fails & Score Caps

### Hard Fails (cap overall score at **5.0** — must fix before merge)
1. Any Tier 1/2 soundness bug, vacuous/weakened specification, unapproved axiom, `sorry`/`Admitted`, or mismatched kernel lockfile.
2. Any failing required CI check, strict lint failure, or flaky/skipped test introduced by the PR.
3. Any personal or machine-private data in a public repository diff.
4. Any false verification claim in the PR description (claiming a test/proof/benchmark ran or passed when it did not on the current commit).

### Targeted Caps (cap overall score at **8.0** — only when strictly applicable)
1. **Real contract regression:** Breaks an existing **documented or real-caller contract** in the repo.
   - *Does NOT trigger* for synthetic representation collisions on untagged untyped trees where the documented API provides an explicit tag/marker.
   - *Does NOT trigger* for synthetic malformed inputs to an untrusted Tier 3 generator (e.g. `core/fast_lift.py`) whose output is independently machine-checked by Lean/Rocq.
2. **Complexity or performance regression:** Introduces an unmotivated **>10% regression** in core suite CPU/steps or Lean/Rocq compile time, **or** resolves edge cases by stacking ad-hoc heuristics (e.g. >2–3× LOC growth in a Tier 3 helper) instead of fixing the underlying representation.
3. **Factual teaching drift (docs, Learn, homepage, or curriculum PRs only):** Teaching prose, trace widgets, diagrams, or CLI snippets teach a nonexistent kernel op, keyword, command, or file path, or display archived/simulated measurements alongside live runs without visible inline provenance.

### Non-Blocking Findings (cannot cap below 9.0)
- Style nits, optional extra diagnostics on Tier 3 tools, hypothetical future extensions outside the PR's stated scope, or follow-up cleanups better tracked as a separate PR.

---

## 4. Anti-Loop & Escalation Rules

To prevent infinite review-patch cycles:

1. **Three-round design cap:** If a PR does not clear >= 9.0 within **3 review rounds**, **stop patching** and escalate to the user with a diagnosis: either simplify the representation/contract, revert the problematic subsystem, or split the PR so verified work can land independently.
2. **Same-file churn alarm:** If two consecutive rounds fail on the **same Tier 3 file** or grow its LOC by >25% without eliminating the failure class, reviewers must flag `[DESIGN-SMELL]` and recommend changing the representation (e.g. explicit tags or separate entry points) instead of requesting another heuristic patch.
3. **No moving goalposts:** Subsequent rounds verify fixes to prior findings and regressions introduced by those fixes — they do not invent new out-of-scope requirements absent from Round 1 and this rubric.
4. **Split large PRs early:** If a Tier 3 convenience feature blocks Tier 1/2 verified work for more than 1 round, split the Tier 3 change out into its own PR.

---

## 5. Reviewer Output Format

Each review must include:
1. **Per-category scores (0–10)** and weighted total, explicitly noting any triggered Hard Fail or Cap.
2. **Findings tagged by severity and trust tier:** `[HARD-FAIL]`, `[CAP]`, `[DESIGN-SMELL]`, or `[NIT]`, with `Tier 1/2/3` and `file:line`.
3. **Simplification check (1–2 sentences):** Did this revision get cleaner or more convoluted? Should any heuristic be replaced with an explicit tag or split out?
4. **Verdict:** `APPROVE (>= 9.0)`, `REVISE (targeted fixes)`, or `STOP & REDESIGN (loop/complexity trigger)`.

---

## 6. Handoff to CI & Merge Monitoring

Keeping design review and PR landing distinct makes CI/review monitoring concrete and finite:

1. **Draft stage (Rubric Gate):** Iterate against `REVIEW_RUBRIC.md` (max 3 rounds). Only mark the PR **Ready for Review** once it clears >= 9.0 with zero Hard Fails/Caps (or the owner approves an exception).
2. **Ready stage (CI & Review Monitoring):** Once Ready, monitor the PR until it lands cleanly:
   - Watch CI until all required checks finish; diagnose any failure (code fix vs. genuine infra flake — never weaken assertions or perf limits silently).
   - Address real GitHub review comments and keep threads resolved.
   - Verify public-repo sweep, lockfile/snapshot freshness, and clean mergeability against `main`.
   - Merge when green and approved, then verify post-merge `main` CI / live artifacts (e.g. website/playground if touched).
   - If a GitHub review triggers a fundamental design change, drop back to Draft and run a fresh bounded Rubric Gate rather than looping indefinitely during CI monitoring.
