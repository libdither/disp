# Pedagogy Review Rubric (`PEDAGOGY_RUBRIC.md`)

Shared review standard for `disp`'s main page (`/`), Learn guide (`/learn/`), and repository documentation (`README.md`, `SYNTAX.typ`, `TYPE_SYSTEM.typ`, `FOUNDATIONS.md`, `GRADUAL.disp`). Complements [`REVIEW_RUBRIC.md`](REVIEW_RUBRIC.md) (PR gate) and [`website/src/lib/playground/RUBRIC.md`](website/src/lib/playground/RUBRIC.md) (Playground viewer & editor).

**Target bar:**
- Overall weighted score **>= 9.0 / 10**
- Every category **>= 8.0 / 10**
- **Zero Hard Fails**

---

## Stage Calibration (Two-Stage Bar)

Disp's homepage and docs currently target an active research audience while the self-improving compiler (`lib/compiler/`, `CONTINUOUS_RSI.md`) is under construction. Grade against the **Research-Stage Bar** today; activate the **Mainstream Bar** once the homepage can demonstrate live spec-to-verified-speedup optimization.

| Stage | Status | What `/` and docs are judged on |
|---|---|---|
| **Stage 1 — Research-Stage Bar** | **Active now** | 60-second legibility for an adjacent-field researcher (PL, verification, compilers, ML synthesis); honest provenance on every metric and claim; zero attention-fighting motion; accurate, concept-first teaching on `/learn/`; up-to-date formal specs and links to `/status/` and `FOUNDATIONS.md`. Do **not** penalize technical terms (`tree calculus`, `bidirectional lenses`, `self-hosted kernel`) or sparse mainstream onboarding on `/`. |
| **Stage 2 — Mainstream Bar** | **Deferred** (activate when live RSI demo lands) | Live constraint -> verified optimization centerpiece on `/`; plain-English hero copy; task-oriented How-To guides (`.opt.disp`, multi-file `given`, `#syntax`, proofs); full CLI and standard library reference docs; frictionless local onboarding. |

---

## Scenarios

Run all six every council round (desktop `1440x900` light + dark, mobile `420x860` light; headless Chromium against a local static build — see `website/scripts/pages-check.mts`).

| ID | Scenario | How to evaluate |
|---|---|---|
| **S1** | **60-second landing (`/`)** | Fresh load on desktop and mobile. Read the hero and default preset (`First program`) as an adjacent-field researcher. Check whether motion fights reading, whether `TreeRules` is self-explanatory, whether **Run** and **Break** work cleanly, and whether presets 2–4 label metric provenance honestly. |
| **S2** | **First hour (`/learn/` §1–§3)** | Read linearly as a programmer who does not know tree calculus. Flag any undefined forward reference, sudden concept dump, notation jump between diagrams/labs/code, or unexplained invariant (such as `true = 0 = [] = t`). Step through `TreeVis` and `SkiTour`. |
| **S3** | **Type system & proofs (`/learn/` §4–§5)** | Step through `TraceWidget`, run examples, click **Break it**, and try fixing a broken snippet. Verify user-facing behavior comes *before* kernel internals, every listed feature has a runnable example or clear deferral, and induction/`guard` mechanics make sense without reading `core/kernel.disp`. |
| **S4** | **Practical workflow & trust audit (`/learn/` §6–§7)** | Check the CLI commands, trust-boundary checklist, "See loopholes pass" demo (and closing the loophole), troubleshooting table, and Quick Reference. Verify every command and red flag matches the live toolchain. |
| **S5** | **Researcher spec audit (docs)** | Follow links from `/` and `README.md` to `FOUNDATIONS.md`, `SYNTAX.typ`, and `TYPE_SYSTEM.typ`. Can a PL researcher find the grammar, core typing/proof judgments, soundness boundary, and open bets in 10 minutes without hitting dead paths or stale numbers? |
| **S6** | **Keyboard & phone (`/` and `/learn/` at `420x860`)** | Navigate with Tab/Enter/Space and touch viewport: open `Gloss` tooltips, step `TraceWidget` and `SkiTour`, run/edit a `Code` block, inspect a long error message, and open sidebar search/contents with zero horizontal overflow or hover-only traps. |

---

## Weighted Categories (0–10 each)

Score scale: **10** = clear, accurate, and effortless for the target reader; **8** = solid with minor rough edges; **6** = usable, but a newcomer hits real friction or avoidable load; **4** = steep jargon cliff, misleading demo, or stale teaching; **2** = broken or actively confusing.

### 1. Progressive Mental Model & Cognitive Load (weight 25)
- Concrete example before abstract formalism; user-facing behavior before compiler/kernel internals.
- Internal op names, capability-row tables, and implementation files belong in `<Deep>` disclosures or reference specs — not main-flow introductory prose.
- No undefined forward references (do not require §3 trees or §4 kernel rows to read §2).
- Surprising invariants (`true = 0 = [] = t`, proof-irrelevance of `qed`, unchecked root scripts vs checked `use`) are addressed head-on rather than left as mysteries.

### 2. Active Learning & Feedback Loops (weight 20)
- Readers are invited to *predict, edit, and verify*, not just click through pre-solved blocks (leveraging `Code.svelte`'s break -> fix feedback and predict-first prompts like `GRADUAL.disp`).
- Troubleshooting and error panels connect real compiler/kernel rejection text to concrete fixes, without silently truncating critical error detail.
- Interactive viewers (`TreeVis`, `SkiTour`, `TraceWidget`) stay synced with the prose around them.

### 3. Accuracy, Freshness & Provenance Honesty (weight 18)
- Every taught operator, keyword, CLI flag, kernel op, and repo path matches the live codebase (`scripts/repo-hygiene.py`, `npm run validate:learn`, `npm run validate:curriculum`, `npm run tour-check`).
- Simulated/archived performance annotations (e.g. x86-64 simulator cycles next to browser Wasm runs) and unchecked demos (`verifyTypes: false`) are visibly labeled inline where the reader sees them.
- Avoid brittle hardcoded exact line counts in prose (prefer approximate figures like `~800-line` or link to `/status/` for live counts).

### 4. Notation & Idiom Coherence (weight 12)
- Tree notation (`t(...)`, `△`, space-separated lab shorthand) and rule metavariables stay consistent across `/`, `/learn/`, Playground, and docs — or carry an explicit one-line bridge wherever a diagram uses shorthand.
- Examples teach one consistent current idiom across surfaces (e.g. tuple literals `(a, b)`, `ErasedForall`, `bin/disp lint`), not a mix of current and retired styles.

### 5. Information Architecture & Audience Routing (weight 12)
- Clear roles across surfaces: `/` (research front door), `/learn/` (guided tour), `/playground/` (interactive lab + curriculum), `SYNTAX.typ`/`TYPE_SYSTEM.typ` (formal specs), `FOUNDATIONS.md` (design rationale), `/status/` (live evidence).
- Consistent navigation labels (avoid calling `/learn/` both `Learn` and `Read the Docs` on the same viewport).
- Distinct entry paths for newcomer, contributor/agent reviewer, and PL researcher.

### 6. Attention Hygiene & Visual Clarity (weight 8)
- No unsolicited fast autoplay animation that interrupts reading a code block on first load.
- Every visual diagram (`TreeRules`, trace states) includes a compact key/legend tied to prose.
- Scannable rhythm: avoid 200-line unbroken walls of code or stacked historical banners before the point of the page.

### 7. Accessibility & Device Reachability (weight 5)
- Every interactive teaching affordance (`Gloss` tooltips, `Code` editors, `TraceWidget`, `SkiTour`, syntax carousel) is keyboard-reachable and touch-usable.
- Zero horizontal page overflow, clipped controls, or unreadable tables at `420x860` in both light and dark themes.

---

## Hard Fails (cap overall score at 5.0 until fixed)

1. Any teaching prose, trace frame, diagram, or CLI snippet that teaches a nonexistent kernel op, keyword, command, or dead repo path.
2. Any runnable example or `breakIt` demo that fails validation, or any block presented as kernel-checked while silently running with `verifyTypes: false`.
3. Any archived/simulated benchmark or cycle badge shown beside a live run without a visible inline provenance label.
4. Any core learning control (`Gloss`, `Code` run/break, `TraceWidget`, `SkiTour`) unusable via keyboard or broken/clipped on a `420x860` phone viewport.

---

## What to Hand Back

1. Weighted overall score out of 10 and per-category scores with one-line reasons, noting which Stage Bar applies and any triggered Hard Fail.
2. At most 12 findings, most severe first, each with: severity (`hard-fail`, `major`, `minor`, `polish`), category, scenario (`S1`–`S6`), exact `file:line` or screenshot evidence, and a one-sentence fix.
3. Up to 3 deferred Stage-2 (Mainstream Bar) ideas tracked separately so they never block Stage-1 rounds.
