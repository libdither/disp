# Graph optimization experiments

This is the original study, including its proposed extensions and measurements.
Its phase numbers and suggested defaults describe that experiment. See the
[current plan](../../../OPTIMIZATION_PLAN.md) for the compiler and verification work.

Start with one question. Can Disp find a cheaper way to run a function, prove that the change is safe,
and recover the cost of finding it? Then give it a specification instead of a function. Eventually let
it change how it searches. The [goal](../../../GOALS.md) stays the same at each scale. The independent checker
decides which answers are admissible and the cost of serving real requests decides which one to keep.

**Promotion rule.** The independent judge reconstructs the required claim for the actual candidate.
Only a checked proof of that claim can admit it to the archive or make it a default. Tests, estimates
and timing never grant permission. If proof or measurement runs out of budget, keep the incumbent.

**Status.** Phases 0–6 now have working, pinned-kernel-verified slices in [lib/wire/](../../../lib/wire/),
backed by the untouched [pinned kernel](../../../core/kernel.disp) ([lock](../../../core/kernel.lock.json)), 37 native
`@x86` checker/frontend views, a content-addressed persistent verified-module disk cache
([mod_cache.disp](../../../lib/frontend/mod_cache.disp)), and a warm `--stdin` verification session
([loader.disp](../../../lib/frontend/loader.disp)). [Immediate next action](#5-immediate-next-action) records
the latest measured numbers and open trust/completeness gaps; sections 1–4 retain the full contract
and design spec.

| Phase | Deliverable | Current status |
| --- | --- | --- |
| 0 | Existing controls | Done ([list.opt.disp](../../../lib/list.opt.disp), [optimizer-study.py](../../../scripts/optimizer-study.py), [perf.py](../../../scripts/perf.py)). |
| 1 | One verified graph rewrite through x86 | Done ([sum4.disp](../../../lib/wire/sum4.disp), [x86_state.disp](../../../lib/wire/x86_state.disp), [sum4.py](../../../bench/wire/sum4.py)). |
| 2 | Typed boxes, branches and array loops | Slice done ([array_sum.disp](../../../lib/wire/array_sum.disp), [x86_regalloc.disp](../../../lib/wire/x86_regalloc.disp), [x86_loop_proof.disp](../../../lib/wire/x86_loop_proof.disp)); loop counter laws remain conditional on supplied nonwrapping witnesses. |
| 3 | Higher-order Disp and symbolic graph evaluation | Prototype slice done ([higher_order.disp](../../../lib/wire/higher_order.disp), [sym_bool.disp](../../../lib/wire/sym_bool.disp), [sym_gate.test.disp](../../../lib/wire/sym_gate.test.disp)); full `FP` lowering and source-machine correspondence remain open. |
| 4 | Search across representations, caches and hardware | Slice done ([search.disp](../../../lib/wire/search.disp), [gpu_wire.disp](../../../lib/wire/gpu_wire.disp), [gpu.py](../../../bench/wire/gpu.py), [rt_fork.disp](../../../lib/wire/rt_fork.disp) opt-in gated pending universal U64 shift/OR/add bridge). |
| 5 | Programs from specifications | Done for bit-twiddling & shift-add slices ([synth_cert.disp](../../../lib/wire/synth_cert.disp), [bit_cert.disp](../../../lib/wire/bit_cert.disp), [bit_cong.disp](../../../lib/wire/bit_cong.disp), [x86.py](../../../bench/wire/x86.py), [wire_evolve.py](wire_evolve.py)). |
| 6 | Search over the optimizer itself | Working on Track A/B ([evolve.disp](../../../lib/wire/evolve.disp), [wire_evolve.py](wire_evolve.py)) and real-repo `ProofPolicy` evolution ([evolve.py](../proof-policy/evolve.py)); shift gate correctly blocked an overfit policy pending tighter stage-1 fuel caps. |

## 1. One verified optimization

### Phase 0. Establish the controls

- Disp already pairs a [readable definition](../../../lib/list.disp) with [a faster implementation and proof](../../../lib/list.opt.disp).
  The [rewrite guards](../../../lib/guards.disp) reconstruct the obligations and the [kernel](../../../core/kernel.disp) checks them.
- [disp-boot](../../../boot/disp-boot/) runs Tree Calculus and [times native code](../../../boot/disp-boot/src/x86.rs).
  The [x86 validator](../../../lib/x86/verify.disp) handles existing first-order lowering and pseudo-instruction rewrites.
  It has no rule yet for a wire graph.
- The [studio](../../../research/linear-effect-wiring/) runs a closed eight-constructor graph calculus in JavaScript.
  Its [override check](../../../research/linear-effect-wiring/core/eval.js) compares supplied examples.
  The [optimizer study](../../../scripts/optimizer-study.py) exercises selection and replay on the existing compiler.
  Neither establishes the new graph translation.

### Phase 1. Sum four words

Start the unsigned 32-bit array reduction with a fixed product of four words.
The answer is their sum modulo $2^{32}$. Four zero-extended words fit the existing native calling
convention in `RDI`, `RSI`, `RDX` and `RCX`. Return the zero-extended low 32 bits in `RAX`.
This tests representation change, a real rewrite and native code without requiring allocation or loops.

1. **Specify.** Write an ordinary Disp reference over four well-formed words. Fix bit order, word width,
   wraparound and the input and output encodings. Follow [the word library](../../../lib/wasm/u64.disp) on the
   source side. Its raw definitions still need proofs for the arithmetic laws used here. The
   [studio codec](../../../research/linear-effect-wiring/core/tree.js) puts the high half first and uses a leaf
   for zero. Disp puts the low half first and uses a leaf for one. Prove conversion on each bit and
   the placement of each half. Include a single set bit at each position in the regression inputs.
2. **Represent.** In the proposed `lib/wire/` library, implement only a flat first-order `Eff` region,
   four copyable inputs, one output, modular addition, edges and a Disp evaluator. Generate the left fold
   from the selected source expression. Prove its evaluation agrees with the original on the stated domain.
   A hand-built graph can test the evaluator and the claim first. Validate the generated graph
   against the actual source again, even if the same proof can be reused.
3. **Rewrite.** Generate the balanced sum by one reassociation. Check the modular associativity lemma
   and replay the rewrite at the actual nodes. Include the original as the zero-search choice.
   The two addition trees have different dependency depths even though both use three adds.
4. **Lower both.** Check each straight-line instruction sequence against its graph using full-state
   [x86 semantics](../../../lib/x86/eval.disp) (`x86_step_with`, since `x86_exec` returns only `RAX` and memory
   and omits preserved registers). Relate live wires to registers, check the return value, preserved
   callee-saved registers (`RBX`, `RSP`, `RBP`, `R12`–`R15`) and untouched memory. If 64-bit adds defer
   truncation until return, prove the low-word law. Reject register exhaustion. Validate any subsequent
   `XPseudo` peepholes separately.
5. **Replay and measure.** Package the exact source claim, graphs, encodings, proof dependencies, rewrite
   trace, instruction streams and emitted bytes. Reconstruct and check the claims in a fresh process before
   timing. Initially declare the [emitter](../../../lib/x86/emit.disp), executable mapping and host runner trusted.
   Bind measurements to the exact bytes. Remove emitter trust only with a checked correspondence between
   the bytes and the modeled instructions.

**Pass when** both candidates have a replayable proof from the Disp specification through the modeled
instructions under the stated trust boundary. Reject a dropped operand, a missing final mask, a wrong
register, a clobbered callee-saved register, and a certificate whose proof is replayed against a mismatched
or false claim (a proof tactic that still validly establishes another true claim is fine; the `Cert` header
must bind the exact claim). Test zeroes, carries and maximal words. Record the decision for one call and
repeated use, including a case where the original stays in place. If no measured saving exists, report no
break-even point. A faster graph interpreter, a new kernel and a speedup on this tiny example are all
independent questions.

### How to score a change

Fix the target and budgets before search. `S` caps retained bytes including reachable dependencies,
`B` caps computation and time, and `H` forecasts reuse. For sequential service charge

$$
L = T_{\mathrm{ready}} + \sum_{i=1}^{H_{\mathrm{actual}}} T_{\mathrm{call},i}.
$$

Charge search, failed attempts, checking, compilation, transfer, installation and reconfiguration once.
For overlapping work measure elapsed service time along the critical path and debit all background work
against `B`. Keep the last verified answer available. For a constant saving $d>0$ per call and extra setup
cost $c$, a change pays when $H d > c$. Score the decision on actual use and keep future requests hidden.

Alternate paired native runs on identical inputs. Record raw timings, measurement noise, code and retained
sizes, time spent checking and the decision log. Use consistent units within a comparison. Simulator work,
critical-path latency (`Span`), configuration bits, erased encoding bits, static area and peak scratch space
are diagnostic counters. [The lifetime study](../../../research/LIFETIME_OPTIMIZATION.md#independent-short-stream)
shows how faster calls can still lose after paying for learning and storage.

## 2. What a graph guarantees

Use a single flat `Graph(Op)` format. A region records its mode, ordered input and output port kinds,
nodes and edges between numbered ports. Node zero is the boundary. `Switch`, `Loop`, `Box` and operations
with child regions expose explicit interfaces. Recursion goes through these constructs, never through a
cycle of ordinary edges. A box has the reference meaning of its body. A faster implementation must justify
the substitution at that interface.

**Reference execution.** Fix a deterministic topological order per region, including nodes whose
outputs have no consumers. Enter only the selected switch arm. A closure body runs on application.
A loop enters with a leaf tag, feeds back the entire state on a fork tag and exits on a leaf tag.
Charge a logical step before entering a node, including each loop iteration, and count nested work.
Give every operation a reference expansion or an explicit transition rule. Preserve faults, requests
and their order. A backend may overlap work once it proves the observable execution is preserved.

### Three separate decisions

| Decision | Input and result | Limit |
| --- | --- | --- |
| Structural validation (`check_mode`) | A finite graph and operation signatures give a wiring error or a checked shape, schedule and outstanding obligations. | Checks syntax and resource use. A mode tag requests a discipline. |
| Conservative analysis | Propagate known facts and propose evidence, such as a bound, a disjoint constructor tag or a handler summary. | An unrecognized case stays open. Replay the evidence or prove the analysis sound. |
| Semantic certification | Check a specific claim about this graph, on this domain, under these handlers and encodings. | Only a checked fact authorizes a transformation that needs it. |

For example, a `Loop` can have matching state ports and still run forever. A `Switch` can use every
input once and map two distinct inputs to the same output. A box can have the right arity and return
the wrong word. All three can pass structural validation.

### Modes and resources

Treat `FP`, `Eff`, `Lin` and `Rev` as named presets over independent restrictions (higher-order closures,
resumption multiplicity, linear resource ownership, tree-only ports, and separate semantic totality/bijectivity
obligations), not four monolithic type systems.

| Requested mode | Structural rules | Evidence needed for use |
| --- | --- | --- |
| `FP` | Higher-order functions, closures and handled operations. | Contracts for calls, captured resources, suspension and resumption. |
| `Eff` | First-order operations, no closures, only handlers that resume once in tail position. | Handler behavior, data representations, effects and permitted reorderings. |
| `Lin` | Closed graph, no dialect operations, every port a linear tree. | Shape preconditions for partial primitives. Request invertibility separately. |
| `Rev` | Closed linear graph with declared finite interfaces, no `Forget` and explicit loop bounds. | Bound proofs and a total bijection on the declared domains, including a checked inverse. |

The order `Rev ≤ Lin ≤ Eff ≤ FP` describes which boxes may be embedded with an appropriate adapter.
It gives no automatic conversion in the other direction. An `Eff` program may go straight to x86 or GPU.
A request for `Rev` stays unfulfilled until the evidence checks. The finite domain predicates and bounds
belong to the contract, since the kind `TreeLin` alone says nothing about bit width.

- Check every endpoint, single producer per input, arity, operation signature, acyclic region nesting
  and wiring, and convexity when extracting a box. Convexity prevents deadlock, not fault, divergence,
  or fuel-accounting reordering: outside pure, total regions, box extraction also requires an ordering
  obligation ensuring that expanding the box preserves the original deterministic schedule, and fuel
  bounds must account for any box-entry step charged by the reference evaluator. Check both arms against
  the same external interface. A linear value passed to a switch is owned by the selected arm. Each
  possible arm must account for it.
- `TreeCopy` and `ClosCopy` allow zero or more uses. `TreeLin`, `ClosLin`, `MemBuf`, `CodeSlot` and
  `ResToken` require one. Only trees enter tree constructors, destructors and the switch scrutinee.
  Pairing yields a copyable tree only for two copyable inputs. Unpairing preserves the input kind.
  Opaque resources travel on separate ports, including through environments and branch context.
- A closure is copyable only if every capture is copyable. Closures stay within `FP`. A closed linear
  box called from `FP` or `Eff` takes copyable tree data across an explicit boundary and returns
  copyable data. Buffer and code handles require their own representation proofs before such lowering.
- An operation signature (`OpSpec`) gives ports, child interfaces, maximum resumption multiplicity and
  requested laws. A definable operation expands into a strictly lower dialect with the children supplied.
  An abstract operation needs a handler or a declared external protocol. Check the implementation and
  its children against the claims. Every ordered effect must pass a matching linear resource token or
  framed buffer. Reject missing ordering edges and residual operations a target cannot interpret.

### What permits a rewrite

Keep three independent facts about a computation. **Does it return on this domain? What can an observer
see? How often may its handler resume?** A handler that resumes once may still write memory. A pure
function may diverge. Compute the summary for the actual handler, arguments and undischarged children.
An unknown law blocks the optimization that needs it.

| Proposed change | Evidence required |
| --- | --- |
| Drop unused work or hoist it onto a new path | Total, fault-free and observationally pure on every newly affected input. Hoisting also requires loop invariance and safe dependencies. |
| Share a repeated call | A dominating evaluation of the same pure function in the same environment on equal inputs supplies the result. Preserve demand and divergence for partial calls. |
| Split or discard a cache | Prove its contents correct and that hiding cache state preserves observable behavior. Account for time and storage separately. |
| Reorder memory operations | Preserve each ordered resource chain or prove accesses independent using [disjoint masks](../../../lib/presheaf/pcm.disp). |
| Replace an entire box | Check its input assumptions in the caller and prove the required relation on outputs, effects, faults and termination. |

`PureTotal`, `PurePartial`, `PureCache` and `OrderedEffect` can abbreviate common cases.
Track termination independently even when a cache is hidden or an operation is ordered.

For example, consider an `Unpair` whose two copyable outputs are unused. On an arbitrary tree it
can fault, so deleting it could change the program. In a branch where the same operand is known
to be a fork, the deletion is safe. The proof depends on the facts available at that point.

## 3. Porting Disp's type system

There are three different jobs here. **Type a graph using today's Disp. Run type predicates on
symbolic graph inputs. Run the checker itself as a graph.** The first job is enough for Phase 1.
Each later job must earn its own trust.

### Fix the meaning before changing the evaluator

Use the existing [Lean](../../../core/lean/Spec.lean) and [Rocq](../../../core/rocq/Spec.v) specifications as the
compatibility target. In particular, `ForallSem` requires a result for **every semantic member** of
the domain. [The symbolic machine](../../../core/sym_machine.disp) evaluates the body first, then computes
the result type at the original argument, then checks the value. Even `Any` as the result type still
requires the body to return. Proof search may be incomplete.

The [refuter design](../../../TYPE_SYSTEM_GOALS.md) asks a different question. A bad finite observation
can refute a promise about returning runs. Unbounded nontermination has no finite timeout witness.
Keep the two meanings explicit when stating a graph contract.

| Claim | What the certificate must establish for each admissible input |
| --- | --- |
| Partial correctness | Every returning execution satisfies the postcondition. Check safety and allowed observable events on every finite prefix. Divergence is permitted. |
| Bounded completion | A valid result appears by the stated bound in the specified reference machine. A completed replay of that many steps without a result refutes this bound. |
| Disp function membership (`Pi`) | A result exists and inhabits the dependent result type. A checked bound suffices, as does a well-founded termination proof. |
| Replacement of a possibly partial program | Preserve the observable trace and termination behavior in both directions, including faults where the interface admits them. Partial correctness of both programs alone is insufficient. |

Pin the input domain with the claim. Quantifying over inputs accepted by a particular checker, as in
the refuter proposal, requires that checker's identity and acceptance relation. Enlarging that domain
creates a new claim. In the existing kernel a better proof search procedure may establish more facts
about the same semantic domain.

### A. Use the current kernel to type a graph

For Phase 1, regard the graph as ordinary Disp data and give it a reference evaluator in Disp.
Keep two descriptions of the boundary. The port signature says what can be wired together. A separate
contract says which values the computation accepts and what it establishes. Use Disp predicates and
dependent families for this contract. There is no new enumeration of semantic types on ports.

Write $A$ for the input predicate, $B(x)$ for the output predicate, $g$ for the graph, $h$ for the
chosen handlers and $R$ for the representation relations. A tuple of ports can have a dependent
product of claims about its fields. Bind later predicates to the actual earlier values. Establish
formation of the predicates at the required universe levels, or use already checked formation facts.

For a pure function the proposed **total graph judgment** means

$$
\forall x,\ u.\quad A(x) \land R_{\rm in}(x,u)
\;\Longrightarrow\;
\exists n,\ v,\ y.\quad
\operatorname{run}_{h}(g,u,n)=\operatorname{Done}(v)
\land R_{\rm out}(x,y,v) \land B(x)(y).
$$

Here $A(x)$ and $B(x)(y)$ denote semantic membership. The evaluator runs for at most $n$ logical steps.
Its other outcomes distinguish a fault, a suspended request and an unfinished run. Prove that
the input encoder covers every member of $A$ and the representation gives an unambiguous observable
result. Otherwise an empty relation could certify any program. For a compiler replacement also relate
$y$ to the **original function's result**. Two inhabitants of the same type can disagree everywhere.
For effects, quantify over related resource states and permitted replies and extend the relation to
the ordered event trace and final ownership.

**First certificate.** For the straight-line sum, derive a step bound $N$ from the schedule and
the costs of the primitive definitions. For each input tuple $x$, use Disp's equality type to compare
the **entire** bounded result with the expected success value

$$
\operatorname{run}(g,\operatorname{encode}(x),N)
= \operatorname{Done}(\operatorname{encode}(\operatorname{sum}_{32}(x))).
$$

Quantify this equality over the input product with `Pi`. Check the constant leaf function as the
witness, since Disp's `Eq` requires a leaf and equal sides. Use a dependent pair (`Sigma`) of a
bound and its proof when the bound varies with the input. Check formation, the reference function's
type and the codec laws as premises. For partial claims quantify over finite runs instead.
Never project a default word from a failed run.

An untrusted pass builds a proof tree for that claim using [existing search](../../../lib/theories/auto.disp).
The verifier reconstructs the expected type and value from the actual graph and requested judgment,
checks them against the certificate, and calls [`check_cert`](../../../core/kernel.disp). A certificate that
the graph is well shaped, or that an arbitrary validator returned true, cannot discharge this claim
without a checked theorem connecting it to execution. Run the first fixtures as checked imports.

### B. Make typing compositional

For Phase 2, give each box a local contract. At a call site show that the actual input satisfies
the precondition, instantiate the result family at that input, and make the proved facts available
to the continuation. A caller may keep an input's mathematical value in a proof after consuming
its linear runtime handle. This grants no second runtime use.

| Graph construct | Local proof obligation |
| --- | --- |
| Edge or fan-out | Substitute the same symbolic value at every use. Copy permission comes from the port discipline. |
| Pair or projection | Use the first field when checking the second (`Sigma`). Justify each projection's shape. Opaque resources stay outside the tree. |
| `Switch` | Refine the scrutinee in each arm. Prove the continuation or derive a contradiction. After the join retain only facts justified on all reachable paths or encoded in the dependent result. |
| `Loop` | Prove the invariant initially, after each feedback edge and at exit. For totality also prove each iteration returns and a well-founded measure decreases on every back edge, or verify a bound. |
| `Box`, application or `exec` | Match the exact callee, environment, domain and family. Check the argument and use that instance of the result contract. A dynamically supplied package needs matching evidence before assuming a result. |
| Abstract operation | Check the handler's behavior, effects, resumption and resources, or expose the request in the enclosing contract. |

A **simulation square** relates two computations through their input and output representations.
For the sum, the upper computation uses tree-encoded words and the lower one uses registers.
Prove that related inputs produce related results. Compose squares along the compiler pipeline
and substitute one inside a larger graph. This is the proposed virtual double category (`RelVDC`).
Start with substitution for pure acyclic wiring, then prove branches, loops, resource framing and
handlers separately. Loop simulations must account for silent steps and rule out infinite stalling
when claiming termination equivalence. Cache checked lemmas and replay each application with its
actual premises. Until a composition rule is proved, check the whole instance or leave it open.

### C. Evaluate type predicates on symbolic wires

For Phase 3, reuse the [current type system](../../../TYPE_SYSTEM.typ) one rule family at a time.
The same graph evaluation rules should run concrete programs and programs with unknown inputs.
An unknown stands for all fillings consistent with the current context. Every symbolic shortcut
must cover every such concrete execution.

1. **Represent values.** Keep concrete values boxed, fresh symbols scoped by the context and
   partially known constructors separate, following `Val`. A user tree with the bit pattern of a
   symbol stays data. Preserve three-valued equality and the pending first operand of equality.
   Carry substitutions, equality and disequality, predicate facts, exact typed signatures, calls
   and contradictions in branch-local environments.
2. **Preserve source shapes.** Disp has leaf, stem and fork. Wires have leaf and fork. One proposed
   injective encoding uses $L$, $F(L,e(x))$ and $F(F(L,e(x)),e(y))$ respectively. Prove round trips
   on the image and check malformed encodings. A source three-way split can then use two binary
   switches. A specialized word or Boolean representation needs its own relation. Encoded code,
   a closure and a pointer to compiled code have different observations.
3. **Relate functions by application.** Represent a source function by code and related captures.
   For every related argument, applying the closure must produce a result related at the family
   instantiated with the original argument. A dependent pair relates the first components and
   then the second at the family selected by the first. For a type-valued result preserve membership
   in both directions at the same universe level. When a context can inspect the original tree,
   also preserve its exact representation or keep that context on the source machine. Absence of
   `Cap.Intensional` alone is insufficient evidence for a representation change.
4. **Run until a decision.** Replace the machine's current application and frame stack with the
   active region, ready wires and pending continuations. Preserve the demand of discarded arguments,
   delayed calls and unselected arms. Pause when an operation needs unknown data. Resume only with
   checked evidence or exhaustive cases. Prove the correspondence between a paused graph and the
   [source machine](../../../core/sym_machine.disp), allowing different internal step counts.
5. **Run the type as a program.** Start membership by applying the actual type to the value.
   An ordinary predicate can answer directly. `Pi`, `Universe` and `W` issue `TyOp.Forall`,
   `TyOp.InUniv` and `TyOp.InW`. Check each request's premises before resuming its continuation.
   Preserve the separate formation goal `Goal.Valid` and membership goal `Goal.Eff`. A predicate
   that returns false can be a well-formed type. For a compiled predicate prove agreement on
   ordinary answers, requests, payloads and resumed continuations. For an unfamiliar predicate
   call the original program through the checked representation boundary or leave the goal open.
6. **Replay proofs.** `TyOp` requests describe what the predicate asks. `ProofOp` trees describe how
   to justify the answer. Runtime operations belong to a third interface. Keep proofs passive and
   descend through finite subproofs using the authorized capability row. Never execute an arbitrary
   handler supplied by a proof. An open branch needs a rule or a checked contradiction.

Port the [kernel's rule families](../../../core/kernel.disp) in the following order. Keep the capability
row independent of the graph mode. Compiling a program to `Eff` grants no additional proof rules.

| Rules to port | What must survive the translation |
| --- | --- |
| `PureOp` | Boolean and effect success, equality, dependent sequencing, cuts, stepping and hypothesis refinement. Split only when justified by the predicate or formation subject. |
| `PiOp`, `UnivOp` | Introduce a fresh argument, check the actual body before the result family, and use the exact verified signature at application. Preserve cumulative levels, strict universe formation and scoped transfer. |
| `IndOp` | Record the original argument and function. Resolve substitutions before checking strict descent. A memoized application must have a justified result. An arbitrary loop back edge grants no induction hypothesis. |
| `WOp`, `TreeRecOp`, `WRecOp` | Check well-founded shapes, dependent child functions and their positions. Preserve the domain evidence for delayed child calls and the exact W domain for its eliminator. |
| `IntensionalOp` | Keep arbitrary structural and equality splits opt-in. `Any` grants no tree inspection. For code that observes source syntax, keep the original Tree Calculus path until those observations are preserved. |

**First worked case.** Replay the [Boolean negation proof](../../../core/kernel.test.disp) under `ROW_BASE`.
Introduce an unknown Boolean. Its predicate allows the leaf and the stem of a leaf. The other
shapes contradict the hypothesis. The graph must send the first case to false and the second
to true. First prove the result is Boolean. Then prove the stronger dependent claim that the
result equals source negation at the original input. Identity passes the first test and fails
the second. Replaying the function introduction under `ROW_PURE` must fail. Replacing the body
by a diverging loop leaves total membership unproved even if the result predicate is `Any`.

### D. Run the checker as a graph

Keep the current [pinned root](../../../core/kernel.lock.json) throughout the port. Distinguish three milestones.

1. **Proof generation.** Symbolic graph execution proposes ordinary Disp proofs about the reference
   evaluator. The old kernel replays each one. If a graph rule has no translation yet, expand it into
   smaller checked claims or report it open. Derived linear, refinement, cubical, separation and
   simply typed rules follow the same route. Keep [optional proof extensions](../../../core/power_kernels.disp)
   separately identified.
2. **Checked acceleration.** Compile supported parts of the old checker to graphs and compare verdicts,
   proof sizes, checking work and peak memory. A drop-in replacement must agree on the exact certificate,
   including malformed proofs, unsupported operations and per-rule step allowances. Simulate the original
   logical step budget even if one compiled operation implements many steps. Keep replay on the pinned
   path until the acceleration has an independent correctness proof.
3. **Optional new root.** A graph-native checker with new proof rules needs its own soundness theorem.
   In Lean and Rocq, connect actual exported checker code to graph execution, the interpretation of
   types, the symbolic environment invariant, each handler and the closed certificate walk. Prove that
   accepted claims imply the original semantics on the supported fragment. Prove preservation of old
   certificates or version the new format and retain the old verifier. Require a demonstrated benefit
   in checking cost, memory and proof maintenance before switching. The closed linear calculus alone
   cannot establish higher-order proof-handler soundness.

**Preserve the module boundary.** Keep the [loader](../../../lib/frontend/loader.disp) responsible for checker
provenance, selected imported claims and declaration order. A `Cert` contains the row, dependencies,
type, value and proof. Check each dependency closed and require its row to be a subset of the caller's.
Preserve per-declaration certificates, packed guard obligations, private premises and
[guard decisions](../../../lib/frontend/module.disp).
A local `let` stays local, a `test` supplies a check, and a guarded rebinding must still pass its guard
under the row in scope. Raw imports contribute no proofs. Matching runtime values do not transfer
a different binding's evidence.

A proof cache must distinguish the exact judgment, graph, domain, encodings, handler implementation,
row, dependencies and checker version. Reuse an open derivation only under its proved assumptions.
Eviction means replay. Use [`Verdict`](../../../lib/verdict.disp) at the search boundary. A replayed proof
gives `Proved`, a checked counterexample gives `Refuted`, and all other outcomes remain `Open`.
Failure to check a particular certificate rejects that certificate.

**Regression gate.** Mirror [the kernel suite](../../../core/kernel.test.disp) and [store tests](../../../core/store.test.disp)
on each supported fragment. Cover a dependent pair whose second field uses the first, polymorphic
identity, multiple signatures, strict recursion, W elimination and a discarded diverging branch.
Reject forged symbols, a bare effect return as proof, a leaked branch assumption, nondecreasing
recursion, type-in-type, a stronger imported row and evidence for the wrong handler. Compare concrete
and symbolic results under fillings. Sampled agreement is a regression check. The soundness argument
must quantify over all fillings.

## 4. Expand only after the first replay

### Phase 2. Reuse proofs in an array loop

Generalize the four-word sum to an arbitrary length, including zero and tails shorter than four.
Introduce `Box`, `Switch`, `Loop` and a linear `MemBuf` as the example needs them. Use the processed
prefix sum as the invariant, the remaining length as the measure and disjoint read ranges as the
memory contract. Check every load is in bounds, the buffer is returned unchanged and the frame
outside it is preserved. Reuse the Phase 1 proof for each full chunk. Compare scalar and unrolled loops.

Extend the graph-to-`XPseudo` validator to structured branches, loop invariants and register allocation.
Check live intervals and balanced spill frames. Fail closed on exhausted registers or unproved aliasing.
Keep the existing [peephole check](../../../lib/x86/verify.disp) as a separate stage.

**Pass when** a new caller reuses the same local arithmetic proof. A wrong tail, overlapping write,
missing decrease or bad spill must fail at the relevant obligation. Record how proof size and checking
time change with the number of calls to the box.

### Phase 3. Compile higher-order Disp

Lower eligible desugared expressions into `FP` before [bracket abstraction](../../../lib/frontend/bracket.disp).
Use the source tree as the reference for validation. Retain the source path for unsupported uses of
reflection. Preserve demand through `Switch` arms and delayed closures. Implement the symbolic rules
in [part C](#c-evaluate-type-predicates-on-symbolic-wires) alongside each new construct.

- Turn statically known calls into boxes. Represent escaping functions with code and environment.
  Keep linear captures in separate linear ports. Reject escapes that would duplicate them.
- Pass the chosen handler explicitly for `Tail1` operations and specialize known handlers. For
  `Affine01` and `Multi`, represent suspension only in the affected region. Require a checked cleanup
  path for abandoned linear state. A continuation that can resume more than once requires a copyable
  live frame and handler environment. Check the whole frame at each suspension.
- Lower to `Eff` after eliminating higher-order calls and non-tail handlers. Retain useful operations
  until the target can implement them or a proof needs their reference expansion.

**Pass when** higher-order list operations, a [staged kernel](../../../lib/stage/) and a supported
[parser](../../../lib/frontend/parse.disp) fragment have replayable source-to-target proofs. Check the
discarded-argument cases, dropped and duplicated continuations and source fallback explicitly.
Report unsupported constructs and the fraction of each workload still on the source path.

### Phase 4. Search over implementations

Move the [search library](../../../lib/search/) and [compiler optimization loop](../../../lib/flywheel/) onto verified
regions. Begin with the Phase 1 and 2 workloads. Keep the incumbent in every search space.

- Explore algebraic alternatives in [e-graphs](../../../lib/search/egraph.disp), specialize known environments,
  unroll or vectorize loops, and select operation implementations. Keep extracted graphs acyclic outside
  explicit loops. Check every step against the [rewrite conditions](#what-permits-a-rewrite).
- Change representations across proved boundaries. Use [representation transport](../../../lib/search/repr_transport.disp)
  for lists and arrays, field layouts and numeric representations. A fixed-width replacement for an
  unbounded natural needs a range proof or checked fallback.
- Treat memoization as a transformation. Prove once that projecting away a private cache whose entries
  are correct preserves the observable result. Instantiate the proof for the exact function, captured
  environment, handler and key equality. Check that lookup, insertion, eviction and merging preserve
  the invariant. Compare shared subexpressions, loop hoisting, bounded tables, tabulation and inline
  specialization under the same budget. Turning recursion into bottom-up evaluation also needs a
  dependency order, coverage of demanded states and a proof that overwritten entries are dead.
- For GPU candidates validate `Eff` to [GPU instructions](../../../lib/gpu/ir.disp), including bounds,
  synchronization and reductions. Compose with [target proofs](../../../lib/gpu/proofs.disp). Declare
  [SPIR-V emission](../../../lib/gpu/spirv.disp) and the Vulkan stack trusted until checked. Charge transfers
  as well as dispatch, and report device-resident workloads separately.

Use cheap counters and [calibrated simulation](../../../lib/x86/sim.disp) to rank proposals. Differential tests
reject bad candidates early. Check survivors before promotion and time on the target. Keep the
[frontier](../../../lib/search/trial.disp) resumable. When distributing work across machines, use
typed content hashes, resource leases, deterministic decision logs, local target measurements and
recovery from an interrupted worker. Keep held-out requests outside the search.

**Pass when** offline replay reconstructs every promotion and refusal. Compare against the baseline
compiler, handwritten controls and doing nothing on fresh [benchmark games](../../../bench/games/), staged
kernels and compiler passes. Report equal-budget gains, losses and refusals by workload and reuse.

### Phase 5. Synthesize from a specification

Allow an input domain, output family, effect and termination requirements, and holes in a graph.
Apply three interpretations to the same specification operations (`Assume`, `Assert`, `SymFresh`, `Hole`).

1. Propose typed fillings from known boxes, enumeration and rewrites. A branching proposer may
   duplicate only copyable state. Pair any metered model-assisted run with a model-free control.
2. Use the [counterexample loop](../../../lib/claim.disp) to test known challenges and return new concrete
   witnesses. Aborting a failed trial must release its linear resources.
3. Run symbolic checking with the requested judgment. Return a proof, a checked counterexample or
   an open obligation. There may be no finite counterexample to a failed proof search.

Feed certified solutions into Phase 4. **Pass when** the verified solve rate exceeds brute force
under equal budgets on fresh arithmetic, bit, data-structure and parsing problems with no supplied
implementation. Report partial, bounded and total specifications separately.

### Phase 6. Improve the optimizer

Represent proposers, rule miners, proof tactics, schedulers, cost predictors and library extraction
as replaceable graph programs. Start with [the existing policy search](../../../lib/flywheel/meta_outer.disp).
Meter idle practice, pruning and nested search against the parent budget. Keep the verifier, objective,
hardware harness, budget enforcer and single-use evaluation streams outside the editable program.

A policy change may either discover faster target code (target improvement) or discover the same certified
artifact more cheaply (discovery improvement, where artifact identity means exact per-request output
equality, not merely equal aggregate cost). Keep the two acceptance checks distinct: rejecting identical
artifacts makes sense only for target search, never for discovery-cost search. Check the policy's interface
and independently verify every delivered per-request result, then compare its performance with the incumbent
on the same structurally fresh, disjoint cohorts in isolation. Keep evidence and rollback state. **Pass when**
three consecutive generations (resetting on rejection) improve verified solve rate or lifetime cost at equal
budgets, both from identical starting libraries and with retained archives. Include a workload or hardware
shift and a case where adaptation should stop.

### Independent experiments

These experiments share the graph contract and cost model. Each has its own acceptance test.
They can inform the main phases without delaying the first CPU result.

**Native execution and just-in-time compilation.** Build a Rust evaluator alongside
[disp-boot](../../../boot/disp-boot/) when profiles justify it. Intern trees for constant-time handle copies
and equality within an arena. Key result caches by the full semantic context and input values.
Mutate a copy-on-write buffer in place only with unique ownership across registers, memo tables,
suspended frames and snapshots. Cross-check results against the Disp reference. Compare arithmetic,
traversal and interpreter workloads against both strict Tree Calculus and native overrides.

Keep a logical `CodePkg` with mode, dialect, boundary signature and body. Validate it before execution.
Thread an exclusive `CodeSlot` through a call and return the unchanged logical package. Private compiled
artifacts may progress from interpretation to handler specialization, verified native code and asynchronous
layout or rewrite search. Key them by canonical code, mode, dialect, handler and environment, representation,
target and calling convention. Bind each promotion to the proof for that context. Swap at a quiescent point.
Replacing observable code requires an explicit update and fresh checks.

**Studio and reconfiguration.** Extend the [self-interpreter](../../../research/linear-effect-wiring/presets/interpreter.js)
with `catalytic_exec` that returns its configuration intact. The copying reference lives in `Lin`.
A tile override may reuse the installed graph. Strip display notes from canonical code. Keep call-site
slots across iterations and coroutine turns, invalidate descendant slots on replacement and keep the
shared artifact cache separate. Bound depth and work. Charge configuration bits on a slot miss and
track payload work and erasures independently. Propagate each output's ready time from the latest
required input plus operation and configuration latency.

Show slot history and critical paths. Check `exec_map` configures once, `exec_adaptive_repl` retains
code across turns, and `exec_self_upgrade` and `exec_hot_swap` serve identical requests. Compare one
slot with two under explicit area and configuration costs. Test agreement with the reference on
all presets. Require a proof before adopting an override outside the experiment.

**Closed linear and reversible graphs.** Retain the [studio calculus](../../../research/LINEAR_EFFECT_WIRING.md)
for bit-level specifications and [physical models](../../../SUBSTRATE_GOALS.md). Lower `Eff` to `Lin` only after
handling abstract operations, lowering opaque resources and making copies and erasures explicit.
Before freezing the closed encoding, choose between today's consuming `Switch` with evidence of
disjoint output images and a switch that preserves the constructor plus a separate `Swap`. Strip only
recoverable metadata from nested closed boxes. Keep contracts and mode identity in the surrounding package.

Schedule checked linear graphs into a `Comb` tree of sequence, parallel composition, permutations and
explicit passthroughs. Prove width checks, scheduling totality and agreement with graph evaluation,
including per-wire `Span`. Use the tree for induction about inversion and self-interpretation.
Compare JavaScript, Disp and Rust results and logical counters on the closed presets.

For `Rev`, prove both directions total and mutually inverse on the declared finite domains.
An injection into a larger domain fails this test. A terminating finite computation $f$ can instead
be embedded as $(x,r)\mapsto(x,r\mathbin{\mathrm{XOR}} f(x))$ with bounded scratch restored to
its initial state. Prove it for every output register $r$, then initialize $r$ to zero to read the
answer. Use fixed-size reversible control or quiescent reconfiguration for dynamic code. Compare
area, wire length and modeled energy in the [fabric experiments](../../../research/SIGNAL_FABRIC.md).

## 5. Immediate next action

### Current measured state

The pinned [kernel](../../../core/kernel.disp) ([lock](../../../core/kernel.lock.json)) is unchanged. Recent speedups
come strictly from 13 extraction-verified `@x86` checker helpers plus 1 handwritten binary `tree_eq`
view (checked against its canonical definition and arity, `23 -> 37` views total),
mark-sweep `ROOT_MEMO` preservation and copying-GC `JIT_PARTIALS` compaction
([elf64.disp](../../../lib/x86/elf64.disp)), desugar-time name-tagged opaque non-`rec` `Eq`/`SimSquare`
theorems ([desugar.disp](../../../lib/frontend/desugar.disp), [auto.disp](../../../lib/theories/auto.disp)), and the
content-addressed, integrity-bound persistent module disk cache for checked and raw unparameterized
imports ([mod_cache.disp](../../../lib/frontend/mod_cache.disp), [loader.disp](../../../lib/frontend/loader.disp)):

- **Verification & test iteration speed** (measured via [perf.py](../../../scripts/perf.py), `DISP_MOD_CACHE=1`
  warm fresh process vs pre-speedup cold baseline):
  - [word_laws.test.disp](../../../lib/wire/word_laws.test.disp) (16/16 verified): `30.4s–56.3s` → `0.63s` (`32.95s` cold; `check` `2.3x–4.4x` faster).
  - [synth_cert.test.disp](../../../lib/wire/synth_cert.test.disp) (68/68 verified): timeout `>300s` → `86.55s` cold (`check` `>8.5x` faster) → `5.58s` warm with raw+checked disk cache.
  - [bit_cert.test.disp](../../../lib/wire/bit_cert.test.disp) (43/43 + 11 checked `SimSquare`s in [bit_cert_examples.disp](../../../lib/wire/bit_cert_examples.disp)): timeout `>300s` → `3.91s` warm.
  - [loader.test.disp](../../../lib/frontend/loader.test.disp) (304/304): `18.08s` → `3.03s` warm (`13.15s` cold).
  - Warm single-proof verification ([evolve.py](../proof-policy/evolve.py)): `~2,414–2,564` verified experiments/hour in `--stdin` sessions (`~1.40s–1.49s`/proof) and `~1,114–1,161`/hour in fresh disk-cached processes (`~3.10s–3.23s`/proof).
- **End-to-end wire evolution & synthesis** ([wire_evolve.py](wire_evolve.py), `237.7s` total
  including Rust `disp-boot` release build and local Disp kernel verification):
  - **Track A** (`track_a_cold_policy`): 5 generations, 4 promotions (`baseline` → `g5:assoc_zero`), stop and rollback controls verified, **192/192** Disp kernel replay tests passed (`67.8s`).
  - **Track B** (4-gen kernel-certified archive synthesis over [bit_specs.disp](../../../lib/wire/bit_specs.disp)): archive grew `0 → 4 → 10 → 16 → 22` across 25 tasks (22 with `BitExpr` references + 3 without `BitExpr` references, excluded from the open-obligation counter by design in [wire.rs](src/wire.rs)); warm archive certified **22/22** referenced tasks (`4/4`, `6/7`, `6/7`, `6/7`) vs **8/22** cold (`0/14` cold in Gen 3–4), with **24** unique `SimSquare` receipts checked by the Disp kernel in `101.7s`.
  - **CEGIS synthesis** (`wire-synth`): 11/11 specs solved; 5/5 mapped specs (`triple_x`, `five_x`, `avg_floor_carryless`, `add_via_xor_and`, `isolate_plus_clear`) kernel-certified, x86-encoded, and GPU-validated (**15/15** tests in `2.54s`).
- **Real-repo `ProofPolicy` evolution** ([evolve.py](../proof-policy/evolve.py), 3 generations + AB/BA gates):
  - Training improved across all 3 consecutive generations (`76.56s → 45.71s → 36.54s → 33.08s`, `2.314x`), rejecting the deliberate regressive control.
  - On disjoint `heldout` (266 decls), the champion (`closure:0:2048,mod:0:2048,full|auto|stage_first`) passed 100% in `90.03s` while `full|auto|default` timed out at `>480s` on [bit_cong.disp](../../../lib/wire/bit_cong.disp) (`>5.33x` lower bound).
  - On unseen-domain `shift` (289 decls), 5 of 6 modules improved or tied, but `lib/x86/verify_laws.disp:tv_mem_get_set_single` missed both `closure:0:2048` and `mod:0:2048` (`42.8s` wasted fallback fuel, `21.17s → 63.14s`). The promotion gate correctly rejected auto-promotion (`promote: false`). Follow-up diagnostics showed `closure:0:512,full|auto|stage_first` removes the cliff (`20.34s` vs `21.17s` baseline on `shift`).

### Concrete next engineering steps

1. **Close remaining local proof gaps.** Connect actual `U64` shifts, `OR`, and addition to `fork_band_zero` in [rt_fork.disp](../../../lib/wire/rt_fork.disp) before enabling the optimized fork packer by default in [elf64.disp](../../../lib/x86/elf64.disp). Supply concrete bounded `U64` counter witnesses for [x86_loop_proof.disp](../../../lib/wire/x86_loop_proof.disp) and generalize `x86_exec` equivalence beyond the three straight-line programs.
2. **Promote a shift-safe default proof policy.** Re-run [evolve.py](../proof-policy/evolve.py) with tighter stage-1 fuel caps (`256–512`, no expensive `mod:0:2048` fallback) and verify simultaneous wins on `train`, `heldout`, and `shift` before changing any default policy.
3. **Expand Phase 3 and Phase 4 scope.** Extend [higher_order.disp](../../../lib/wire/higher_order.disp) and symbolic graph evaluation toward real higher-order list/parser fragments, and wire real hardware benchmarks ([sum4.py](../../../bench/wire/sum4.py), [x86.py](../../../bench/wire/x86.py), [gpu.py](../../../bench/wire/gpu.py)) into [perf.py](../../../scripts/perf.py) alongside the [existing optimizer study](../../../scripts/optimizer-study.py).
