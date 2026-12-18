# Rattle / AnTT — Anthropic

**Repo:** [anthropics/rattle](https://github.com/anthropics/rattle) · Apache-2.0 · unmaintained research preview
**Verified:** 2026-12-18 against the [initial release of 2026-12-17](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/README.md#rattle)
**Scope:** Ran both AnTT kernels and inspected the Rattle proofs. The full Rattle bootstrap and performance measurements were not repeated.

## What it is

Rattle is a Rust-like systems language released as an [unmaintained research preview](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/README.md#rattle). AnTT is the proof assistant in which programmers write its
contracts and proofs. In Rattle’s zlib compressor, a programmer can replace a loop with
handwritten vector instructions, prove that the replacement gives the same answer, and carry
the proof through to the bytes of a Linux executable.

Compare [Verus](verus.md), which checks contracts with an SMT solver and trusts the Rust
compiler to preserve behavior. Rattle combines the computational equality familiar from
[Cubical Agda](agda-cubical.md) with the kind of compiler correctness theorem found in
[CakeML](cakeml-pancake.md).

## Why cubical equality matters here

Suppose two layout algorithms compute the same field offset for every field number.
A later pass takes the *function* computing those offsets as an argument. To replace it
inside that pass, a proof about each individual number has to become an equality of functions.

AnTT’s [`fun_ext`](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/third_party/redtt/lib/src/Path.antt#L65-L73) does this by exchanging two arguments. Given a path for
each input, fix a position along the path and evaluate every input there. That gives a
function at each position, with the original functions at the two ends. The [field layout proof](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/abi/layout/lemmas/Orders.antt#L132-L147)
uses exactly this step to replace the offset function under a call to `at_offsets`.

## What reaches the executable

1. **State a contract.** Callers reason from [the callee’s contract](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/logic/README.md#big-ideas). For example,
   [the compressor](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/zip/src/lib.rt#L25-L50) must write a stream that the reference decoder maps back to the input.
   Two compressors can choose different bytes and both be right.
2. **Check the program the compiler sees.** The compiler [quotes its intermediate representation (MIR)](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/proving/quote/src/lib.rt#L4-L27) as AnTT terms. A [checker written in AnTT](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/logic/checker/README.md#big-ideas) takes a derivation as data,
   checks the rule applications and leaves goals for the author. The MIR reconstructed from those
   steps has to agree with the quoted body. The [source-to-MIR translation](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/README.md#overview) is trusted.
3. **Connect that claim to bytes.** [`IsBuiltFrom`](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/codegen/specs/Program.antt#L78-L88) takes a verified claim about MIR to a
   claim about the emitted file. For programs with assembly, [`IsBuiltWithRoutines`](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/build/assembled/specs/Assembled.antt#L28-L46)
   also ties the routines to their assembled bytes. Under the [backend theorem](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/refinement/README.md#the-theorem), fair
   executions on the x86-64 Linux model must match permitted MIR behavior, including the order of
   observable system calls, subject to the stated exceptions. [Foreign calls](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/docs/THREAT_MODEL.md#with-foreign-code) take their
   contracts as axioms and stop the guarantee at MIR.

An optimized program may narrow the choices the specification allows.
In the [expression compiler example](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/exprc/README.md#connecting-to-the-x86-model), the observable result is a particular string on
standard output and exit status zero, assuming a suitable launch and successful writes.
The theorem says nothing about how quickly that happens.

## A fast path with one possible answer

A compressor can have many valid outputs. An [`asm fn`](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/logic/assembly/README.md#big-ideas) has a stricter rule. For inputs
meeting its precondition, the contract must determine a unique answer, including changes to mutable
arguments. The ordinary body and the assembly each have to deliver it if they return. Sharing a
weak specification would leave room for callers to observe a difference.

Consider [`hash_pass`](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/deflate/src/passes.rt#L25-L71). The reference loop writes one hash at a time. The AVX-512 loop
writes eight at a time into the same 1,024 slots. Its [proof](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/deflate/proofs/HashPass.antt#L92-L115) separately establishes
that the output is allowed, that it is the only allowed output, and that the instructions compute
it. A caller needs none of that detail.

There is a second useful boundary inside the [compression algorithm](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/README.md#the-algorithms). A planner estimates
which matches will be cheap. The final pass checks each proposed match against the input before
emitting it. A bad price estimate can waste space without invalidating the stream.

### What the timings measure

In preliminary benchmarks, Anthropic [reports](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/benchmark/README.md#results-preliminary) that on AMD Zen 5 the assembly variant decoded whole held-out files at
**1.56×** libdeflate’s throughput in warm processes. On 4 KiB pieces in fresh processes it managed
**0.36×**. Even the faster variant without the added assembly reached **1.51×** on the first
workload. The [faster](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/variants/faster/src/lib.rt#L18-L25) and [assembly](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/variants/assembly/src/lib.rt#L13-L24) variants call the same inflate routine.
The compressor’s vector loop cannot explain the decoding speedup.

The [driver](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/benchmark/README.md#method) times calls, checks outputs and leaves memory unmeasured. The authors
[changed output allocation](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/benchmark/README.md#data) after seeing timings on the 42-file set. These
numbers support native performance on a particular workload. They give little guidance on which
replacement to choose for a different caller.

## What the checker has to trust

AnTT’s [main kernel](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/overview.md#what-a-verdict-rests-on) rechecks elaborated terms. The authors count 17,238 lines in the
kernel alone. Its [native operations](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/kernel/judge.md#what-a-yes-rests-on) can compute answers
without comparing them against the checked definitions. Rattle also trusts [the driver, caches and build](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/docs/THREAT_MODEL.md#what-is-trusted), and documents [known problems](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/docs/THREAT_MODEL.md#known-holes) with axioms, caches and contracts.

[`antt-core`](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/core-checker.md#what-it-trusts) can replay finished terms through both kernels. The slower checker is a port
of the faster one. They share input handling. The authors describe an [unpublished Lean proof](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/kernel/proved.md#what-is-proved) for translated rules of the slower checker, with a model for a complete axiom-free
set of definitions. That result does not cover the default checker.

Rattle’s [bootstrap](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/README.md#bootstrapping) compares two optimized builds byte for byte. The compiler binary
itself links foreign code and remains trusted. A [separate replay procedure](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/bootstrap/recheck/README.md#what-a-compilers-claim-leaves-out) has
narrower coverage and excludes inline assembly. The [machine model](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/docs/THREAT_MODEL.md#the-machine) adds another
assumption. The team tests the Lean model against hardware and assumes the AnTT model agrees.

### What we checked

We built `antt-core` from the pinned release with overflow checks enabled and ran each of the
[theory fixtures](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/fixtures/README.md#fixtures--programs-with-pinned-verdicts) separately with `--kernel new` and `--kernel proved`.
Both accepted all 192 positive cases and rejected all 161 negative ones. One [rejection](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/fixtures/reject/theory/J4AnArgumentThatIsNoCofibration.core.antt#L1-L10)
had different error names, `ExpectedCofibration` and `TypeMismatch`. The [fixture labels](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/kernel/proved.md#where-it-differs-from-antt-judge)
follow the main kernel.

We also checked a dependent function extensionality proof directly in the core language.
Both kernels accepted it without axioms or native extensions. Fixing the path at its starting
point instead of varying it made both report `BoundaryMismatch`. This exercises the equality
rule in isolation. It does not replay the compiler or zlib proofs.

## Scorecard

| Axis | Score | Evidence | Clauses |
|---|:--:|---|---|
| G1 Substrate | ✅ 83% (quoted MIR) | Rattle [quotes MIR](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/proving/quote/src/lib.rt#L4-L27) and [calls AnTT](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/antt/src/project.rt#L592-L606) as a library, receiving an interface or errors. | 1 · ½(foreign kernel) · 1 — the self-hosted compiler handles terms and derivations, but the [final proof check](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/antt/src/lib.rt#L4-L14) runs in Rust |
| G2 Specification | ✅ 100% (cubical paths) | AnTT’s [function extensionality](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/third_party/redtt/lib/src/Path.antt#L65-L73) turns pointwise paths into a path between functions. The compiler [uses it to prove field layout](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/abi/layout/lemmas/Orders.antt#L132-L147). | 1 · 1 · 1 — [dependent cubical types](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/README.md#antt), composable proofs of program contracts and computing paths without an extensionality axiom |
| G3 Trust | ◐ 30% (related kernels) | The [main kernel](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/overview.md#what-a-verdict-rests-on) exceeds the rubric’s size range. [Replay](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/core-checker.md#what-it-trusts) shares code ancestry and input handling. | 0 · ½(trusted native operations) · ½(related checkers) — proof terms and assembly replacements are checked, but the kernel [trusts native reductions](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/kernel/judge.md#what-a-yes-rests-on) and the [reported consistency proof](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/kernel/proved.md#what-is-proved) applies only to the slower checker under further conditions |
| G4 Execution | ✅ 85% (x86-64 Linux) | The [backend theorem](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/refinement/README.md#the-theorem) covers verified builds without foreign code. The [benchmark](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/benchmark/README.md#method) times native calls outside the proof. | 1 · 1 · ½(external timing) — [native performance](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/benchmark/README.md#results-preliminary) and a proof from MIR to a modeled process. The driver reports time alone |
| G5 Search | ◐ 42% (proof search) | AnTT [searches backward through lemmas](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/primer-tactics.md#search-l-prove-the-goal-by-applying-lemmas-backward). Its [profile-guided build](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/tools/pgo/build.sh#L5-L6) uses runs on its own libraries to optimize both checkers. | ½(proof search) · ½(checker only) · 0 · ½(checker profiling) — the kernel checks proposed proofs without ranking implementations by cost. [Profiling the checker](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/antt/docs/overview.md#where-to-go-next) improves its build, with no generated practice specs or search over its own code |

## Where disp differs

The [pointwise guard in disp](https://github.com/libdither/disp/blob/c251284332ddbfd232e9f29f821f17d9e61a7875/lib/guards.disp#L53-L62) asks a replacement to agree with the existing function on
every input. The [scoring function](https://github.com/libdither/disp/blob/c251284332ddbfd232e9f29f821f17d9e61a7875/lib/search/scorer.disp#L97-L105) can then compute the cost of the accepted replacement.
Rattle separates the two jobs. Its proofs constrain behavior, while a build setting selects
among [three zlib implementations](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/examples/zlib/README.md#three-implementations). The [compiler’s own profile](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/tools/profile/README.md#remaking-the-compilers-profile)
steers optimization without searching for implementations of a contract.

## What disp could borrow

**Test the rule for accepting a rewrite.** Rattle’s tests prove that [inlining a call that returns seven is allowed](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/build/theory/tests/lemmas/Examples.antt#L124-L139) and that [returning eight or looping forever is impossible under the same rule](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/build/theory/tests/lemmas/Examples.antt#L267-L289). This tests the strength of the rule even if the current optimizer
never proposes either bad rewrite.

**Check for progress before ranking by cost.** The [backend theorem allows an immediate stack overflow](https://github.com/anthropics/rattle/blob/3237c1496bb7566637d2bacf51c67d8c984d4e56/rattle/compiler/backend/refinement/README.md#limits). A search rewarding short runs could favor a program that never delivers a
result. The [x86 tactic search in disp](https://github.com/libdither/disp/blob/c251284332ddbfd232e9f29f821f17d9e61a7875/lib/flywheel/x86_flywheel.disp#L20-L54) already checks that the baseline finishes and
that candidates match its result on the sample. Keep that check alongside any general proof
that permits resource failure.

## Verdict

Rattle is a strong reference for proving a native replacement correct and making the proof
survive linking. The open problem for disp is how to find the replacement automatically and
choose it using costs measured on the caller’s workload.
