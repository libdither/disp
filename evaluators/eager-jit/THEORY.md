# General Theory of JIT Compilation — Mapped to Tree Calculus

A Just-In-Time (JIT) compiler is not a bag of ad-hoc tricks. Across five decades of VM research, almost every JIT technique reduces to one core equation — **online partial evaluation** — combined with three runtime mechanisms: **feedback**, **speculation with deoptimization**, and **lazy materialization**.

This document reviews that general theory from primary sources and translates each piece into disp's eager hash-consed tree calculus.

---

## 1. The unifying foundation: JIT = online partial evaluation

In 1971 Futamura observed that specializing an interpreter `int` to a fixed program `source` using a partial evaluator `mix` produces a compiled target program — the **first Futamura projection**:

$$\text{target} = \llbracket\text{mix}\rrbracket\ [\text{int},\ \text{source}]$$

([Jones, Gomard & Sestoft 1993, p. 23](https://web.archive.org/web/20251015212931id_/https://www.itu.dk/~sestoft/pebook/jonesgomardsestoft-letter.pdf#page=23)). Specializing `mix` to `int` yields a standalone compiler (second projection), and specializing `mix` to itself yields a compiler generator (third projection) ([p. 24](https://web.archive.org/web/20251015212931id_/https://www.itu.dk/~sestoft/pebook/jonesgomardsestoft-letter.pdf#page=24)).

Ahead-of-time (AOT) partial evaluation often stalls on dynamic languages because too little is statically fixed: types, call targets, and even code shapes depend on runtime values. A **JIT compiler** solves this by doing partial evaluation *online*, after profiling has revealed which values and branches are effectively constant during this run:

> "Compiled code is derived automatically using partial evaluation while incorporating these specializations. This makes partial evaluation practical in the context of dynamic languages: It reduces the size of the compiled code by including only the parts of operations relevant for a particular program." — [Würthinger et al., PLDI 2017, p. 1](https://chrisseaton.com/rubytruffle/pldi17-truffle/pldi17-truffle.pdf#page=1)

This connects directly to disp's own staging axis in [`research/OPTIMIZER.typ`](../../research/OPTIMIZER.typ): memoization, partial evaluation, JIT, and AOT are the same specialization operation parameterized by *when* and *how much* input is fixed.

### What this equation says for tree calculus

In [`evaluators/rust-eager/crate/src/reduce.rs`](../rust-eager/crate/src/reduce.rs), the interpreter is a single fixed function:

```text
reduce(arena, f, x) -> handle
```

where `f` is a hash-consed tree handle. Specializing `reduce` to a hot constant handle `f = F₀` (the first Futamura projection) peels away every static dispatch inside `F₀`:

- Every `S(c, b)` node inside `F₀` becomes direct control flow rather than an arena lookup + enum match + stack-frame allocation.
- Every `K v` inside `F₀` becomes a constant immediate handle (and any `S (K (K w)) b` collapses straight to `return w`, statically eliminating `b x`).
- Every `triage(w, u, b)` inside `F₀` becomes a 3-way tag switch directly on the low 2 bits of `arena.nodes[x]`, with `w`, `u`, `b` already known constants.
- Bracket-abstraction routing combinators (`S`, `K`, `I` chains emitted by `src/elab/cir.ts`) fold away completely into straight-line register moves — turning combinator soup back into something like direct supercombinator / STG-style machine code ([Peyton Jones 1992, p. 5](https://www.microsoft.com/en-us/research/wp-content/uploads/1992/04/spineless-tagless-gmachine.pdf#page=5)).

---

## 2. The four JIT architectures (and how they fit tree calculus)

Modern JITs organize online partial evaluation in four main ways. They are not mutually exclusive; production VMs often combine them across tiers.

### A. Method / Combinator-Tree JIT (Self, HotSpot, V8 TurboFan)
Compile one hot unit of code (a method, closure, or in tree calculus a hot **fork handle `f`**) into a native function `fn(arena, x) -> u32`, using runtime feedback to inline hot callees.

- **Tree-calculus fit:** *Very strong for Tier 2.* Because disp compiles every definition into a stable hash-consed tree ([Jay 2021, p. 54](https://raw.githubusercontent.com/barry-jay-personal/tree-calculus/master/tree_book.pdf#page=54): *"A curious property of bracket abstractions is that they are always stable"*), a hot function handle `f` *is* a self-contained static AST whose sub-expressions are other immutable handles. Walking `f`'s static `S`/`K`/`triage` spine recovers its full multi-argument body — without needing source code or debug tables.
- **Weakness:** Dynamic higher-order calls (`apply(unknown_f, arg)`) and partial applications built at runtime (`△ a b`) need inline caches or specialization to avoid indirect calls.

### B. Tracing & Meta-Tracing JIT (Dynamo, LuaJIT, PyPy, Pycket)
Instead of compiling whole functions, record the *linear execution path* (a trace) through a hot loop — automatically inlining across every function call, closure, and interpreter dispatch along that path — and compile that linear trace with guards at every branch ([Bolz 2012, p. 26](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=26)).

In **meta-tracing** (PyPy), the tracer watches the *interpreter itself* run a user program and unrolls the interpreter's dispatch loop, giving up to 50× speedups across dynamic languages from one shared JIT backend ([Bolz 2012, p. 3](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=3)).

- **Tree-calculus fit:** *Uniquely good for self-interpretation and `fix` loops.* Because tree calculus has no built-in `while` loop — all iteration is recursion through `fix` (or `m_advance` stepping a `Machine` state) — a tracing JIT naturally records one trip around a `fix` recursion, turns the recursive tail-call into a native machine jump back to the top of the trace, and collapses higher-order combinators (`map`, `fold`, checkers, and even metacircular evaluators) in one shot.
- **Weakness:** Path explosion on branchy tree-walking code (like a type checker with many `triage` arms), where traces abort or sprout dense guard-failure side-bridges ([Bolz 2012, p. 50](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=50)).

### C. Partial Evaluation of AST Interpreters (Truffle / Graal)
Write a self-specializing AST interpreter where each node records runtime type/shape profiles and rewrites itself to specialized variants; once hot, an optimizing compiler partially evaluates the interpreter over that fixed AST ([Würthinger et al., PLDI 2017, p. 1](https://chrisseaton.com/rubytruffle/pldi17-truffle/pldi17-truffle.pdf#page=1)).

- **Tree-calculus fit:** *Conceptually identical to compiling a hash-consed tree `f`*, except we must **never** mutate `f` itself (since `f` is also inspectable data — see [`REFLECTION_AND_OPT.md`](REFLECTION_AND_OPT.md)). Instead, the profile/specialization metadata lives in a side table indexed by `f`'s handle.

### D. Fast-compile baselines: Copy-and-Patch & Lazy Basic Block Versioning (LBBV)
Heavy optimizing compilers (LLVM, Graal) take milliseconds per function — often longer than a short-lived script or test file takes to run. Two modern techniques solve Tier 1 compile latency:

- **Copy-and-Patch** ([Xu & Kjolstad, OOPSLA 2021, p. 1](https://arxiv.org/pdf/2011.13127#page=1)): pre-compile tiny binary machine-code **stencils** with holes for constants/targets using an AOT compiler (Clang/LLVM) at build time; at runtime, JIT compilation just `memcpy`s stencils and patches the holes. Compiles **2–3 orders of magnitude faster** than LLVM while generating code ~14% faster than LLVM `-O0` ([p. 1, p. 3](https://arxiv.org/pdf/2011.13127#page=3)).
- **Lazy Basic Block Versioning (LBBV)** ([Chevalier-Boisvert & Feeley, ECOOP 2015, p. 1](https://arxiv.org/pdf/1411.0352#page=1), used in CRuby's YJIT): compile basic blocks lazily on first execution, propagating observed value types/tags forward into successor block versions (capped to prevent bloat). Eliminates ~71% of dynamic type tests with no SSA graph or global dataflow analysis.

- **Tree-calculus fit:** *Ideal for Tier 1.* Tree calculus has only 3 node tags (`Leaf`, `Stem`, `Fork`, plus `K`-shape) and ~5 core operations. Copy-and-patch stencils for `S`, `K`, `triage`, `mk_stem`, `mk_fork`, and `k_check` are tiny; LBBV naturally specializes a `triage` continuation to the exact tag (`Leaf`/`Stem`/`Fork`) that just arrived!

| Paradigm | Best at in tree calculus | Main failure mode |
|---|---|---|
| Combinator-tree JIT (Tier 2) | Compiling hot static definitions & their `S`/`K`/triage spines | Indirect calls to dynamically assembled trees |
| Tracing / Meta-tracing | `fix` loops, higher-order folds, collapsing self-interpreters (`m_advance`) | Trace explosion on branchy checkers / AST walkers |
| Copy-and-Patch (Tier 1) | Sub-millisecond baseline compilation of warm trees | No cross-block register allocation or escape analysis |
| LBBV (Tier 1 / 1.5) | Eliminating redundant tag/K-shape checks across `triage` branches | Version cap needed on polymorphic combinators |

---

## 3. Feedback, speculation, and provably sound deoptimization

Why can a JIT often beat an AOT compiler on dynamic or higher-order code? Because it **speculates** based on runtime feedback and **deoptimizes** when a rare case breaks the speculation.

### Runtime feedback via Inline Caches (PICs)
Hölzle, Chambers & Ungar introduced **Polymorphic Inline Caches (PICs)** to speed up dynamic dispatch and simultaneously collect runtime type profiles at every call site ([ECOOP 1991, p. 1–2](https://bibliography.selflanguage.org/_static/pics.pdf#page=1)). Feeding those observed targets back into an adaptive recompiler lets the JIT **inline dynamically-dispatched calls** behind cheap guard checks ([Hölzle & Ungar, PLDI 1994, p. 1](https://bibliography.selflanguage.org/_static/type-feedback.pdf#page=1)).

In tree calculus, there are no classes or vtables — **handles and tree shapes play that exact role**:

- **Call-site feedback (`apply(f, x)`):** which concrete `u32` handle(s) for `f` appear at a dynamic application site (e.g., the `self` / `go` recursive function, or a higher-order callback like `f` in `list_map`)? If monomorphic (`f == F₀`), inline `F₀` behind `if f != F₀ { deopt() }`.
- **Shape feedback (`triage` and `S`-rule K-checks):** does `x` almost always arrive as a `Fork(Leaf, k)` (a `Nat` successor) or `Leaf` (`zero`/`true`)? Does `c x` in `S(c, b)` *never* return a `K`-shaped fork on this path? If so, hoist or bias the branch and guard the rare case.

### Dynamic Deoptimization and its formal soundness
Speculative code is only safe if the VM can bail out whenever a guard fails. **Dynamic deoptimization** — originally invented in Self so optimized code could still be debugged and live-edited at full speed — reconstructs exact unoptimized interpreter stack frames from compiler metadata at discrete interrupt/guard points, then resumes execution in the interpreter ([Hölzle, Chambers & Ungar, PLDI 1992, p. 1](https://bibliography.selflanguage.org/_static/dynamic-deoptimization.pdf#page=1)).

Crucially, this is **formally sound**, not a heuristic hack. Flückiger et al. (POPL 2018) model speculative JIT IR with explicit `assume(predicate) -> deopt(frame_state)` instructions and prove that standard optimizations (constant folding, dead code elimination, inlining) plus deoptimization-specific rewrites (predicate hoisting, assume composition, unrestricted deoptimization) preserve exact program semantics ([arXiv:1711.03050, p. 1](https://arxiv.org/pdf/1711.03050#page=1)).

For disp, notice how clean a deoptimization target is: `rust-eager`'s interpreter state is *literally* `(cur_f, cur_x, stack: Vec<Cont>)` ([`reduce.rs:55-57`](../rust-eager/crate/src/reduce.rs#L55-L57)) — the exact same state machine already formalized in [`lib/core/machine.disp`](../../lib/core/machine.disp)! Reconstructing an interpreter state on a guard failure means pushing the pending `Cont` frames (`ApplyTo`, `ApplyResultTo`, `SAfterCx`, `Memo`) and handing `(cur_f, cur_x)` back to `reduce_spine`.

---

## 4. Allocation removal & Partial Escape Analysis

In functional and tree-calculus programs, the dominant runtime cost is usually **allocating and hash-consing short-lived intermediate nodes**: temporary pairs, unary `Nat` forks `△ △ k`, partial applications `△ a b`, and `Option`/`List` wrappers that are created and immediately triaged away a few steps later.

Traditional all-or-nothing escape analysis fails as soon as *any* unlikely branch (like a guard failure or an error return) lets an object escape ([Stadler 2014, p. 3](https://ssw.jku.at/Teaching/PhDTheses/Stadler/Thesis_Stadler_14.pdf#page=3)).

**Partial Escape Analysis (PEA)** in Graal ([Stadler 2014, p. 16, p. 58](https://ssw.jku.at/Teaching/PhDTheses/Stadler/Thesis_Stadler_14.pdf#page=58)) and **trace allocation removal** in PyPy ([Bolz 2012, Ch. 6, p. 28, p. 49](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=49)) fix this by making allocation control-flow sensitive:

1. Keep newly created objects **virtual** (their fields live in CPU registers; nothing is allocated in the heap/arena).
2. If the object is consumed inside the compiled region (e.g., immediately triaged or its fields extracted), the allocation **disappears completely**.
3. Only on a branch where the object *actually escapes* (returned to caller, written to the memo table, passed to an unknown function, or live at a failing guard / deoptimization point) does the compiler **materialize** the real heap object on the fly ([Stadler 2014, p. 58](https://ssw.jku.at/Teaching/PhDTheses/Stadler/Thesis_Stadler_14.pdf#page=58)).

In tree calculus, materializing a virtual `Stem(c)` or `Fork(l, r)` is just calling `arena.stem(c)` / `arena.fork(l, r)` on the cold exit edge — which produces the **exact canonical hash-consed `u32` handle** that the interpreter would have built. That single mechanism is the bridge between native register speed and bit-exact self-reflection (explored next in [`REFLECTION_AND_OPT.md`](REFLECTION_AND_OPT.md)).

---

## Primary sources (verified)

- Jones, Gomard & Sestoft (1993), *Partial Evaluation and Automatic Program Generation* — [Futamura projections, pp. 21–24](https://web.archive.org/web/20251015212931id_/https://www.itu.dk/~sestoft/pebook/jonesgomardsestoft-letter.pdf#page=23).
- Hölzle, Chambers & Ungar (ECOOP 1991), *Optimizing Dynamically-Typed Object-Oriented Languages With Polymorphic Inline Caches* — [PICs & type feedback, pp. 1–4](https://bibliography.selflanguage.org/_static/pics.pdf#page=1).
- Hölzle, Chambers & Ungar (PLDI 1992), *Debugging Optimized Code with Dynamic Deoptimization* — [on-demand deoptimization, p. 1](https://bibliography.selflanguage.org/_static/dynamic-deoptimization.pdf#page=1).
- Hölzle & Ungar (PLDI 1994), *Optimizing Dynamically-Dispatched Calls with Run-Time Type Feedback* — [adaptive type-feedback inlining, p. 1](https://bibliography.selflanguage.org/_static/type-feedback.pdf#page=1).
- Peyton Jones (JFP 1992), *Implementing lazy functional languages on stock hardware: the Spineless Tagless G-machine* — [unboxed values on stock hardware, p. 5](https://www.microsoft.com/en-us/research/wp-content/uploads/1992/04/spineless-tagless-gmachine.pdf#page=5).
- Bolz (PhD thesis, 2012), *Meta-Tracing Just-in-Time Compilation for RPython* — [meta-tracing, p. 3](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=3); [guards & fallback, p. 26](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=26); [allocation removal, p. 28, p. 49](https://cfbolz.de/stuff/cfbolz-meta-tracing.pdf#page=49).
- Stadler (PhD thesis, 2014), *Partial Escape Analysis and Scalar Replacement for Java* — [partial escape problem, p. 3](https://ssw.jku.at/Teaching/PhDTheses/Stadler/Thesis_Stadler_14.pdf#page=3); [contributions, p. 16](https://ssw.jku.at/Teaching/PhDTheses/Stadler/Thesis_Stadler_14.pdf#page=16); [lazy materialization, p. 58](https://ssw.jku.at/Teaching/PhDTheses/Stadler/Thesis_Stadler_14.pdf#page=58).
- Chevalier-Boisvert & Feeley (ECOOP 2015), *Simple and Effective Type Check Removal through Lazy Basic Block Versioning* — [LBBV type-test removal, p. 1](https://arxiv.org/pdf/1411.0352#page=1).
- Würthinger et al. (PLDI 2017), *Practical Partial Evaluation for High-Performance Dynamic Language Runtimes* — [online partial evaluation + deopt, p. 1](https://chrisseaton.com/rubytruffle/pldi17-truffle/pldi17-truffle.pdf#page=1).
- Flückiger et al. (POPL 2018), *Correctness of Speculative Optimizations with Dynamic Deoptimization* — [formal soundness of `assume` + deopt, p. 1](https://arxiv.org/pdf/1711.03050#page=1).
- Xu & Kjolstad (OOPSLA 2021), *Copy-and-Patch Compilation* — [stencil library & compile speed, pp. 1–3](https://arxiv.org/pdf/2011.13127#page=1).
- Jay (2021), *Reflective Programs in Tree Calculus* — [stability of bracket abstractions, p. 54](https://raw.githubusercontent.com/barry-jay-personal/tree-calculus/master/tree_book.pdf#page=54).
