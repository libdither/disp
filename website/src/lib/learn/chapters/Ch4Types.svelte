<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Deep from '../Deep.svelte'
  import Code from '../Code.svelte'
  import TraceWidget, { type Frame } from '../TraceWidget.svelte'
  import { samples } from '../code-samples'

  const checkFrames: Frame[] = [
    {
      title: '1. Introduce a fresh symbolic input assuming Bool.',
      state: 'assume u : Bool   (unforgeable symbolic handle, LPred(u, Bool))',
      html: 'To check <code>bool_to_nat : Bool -&gt; Nat</code>, the untrusted proof searcher (<code>lib/prover/auto.disp</code>) proposes a <code>PiOp.Check</code> step and <code>core/kernel.disp</code> mints an unforgeable symbolic unknown <code>u</code> constrained by <code>Bool</code>.'
    },
    {
      title: '2. Run the body until it needs to inspect u.',
      state: 'eval: if (u) { 1 } else { 0 }   →   paused on triage(u)',
      html: 'The symbolic machine (<code>core/sym_machine.disp</code>) evaluates <code>if (u) &#123; 1 &#125; else &#123; 0 &#125;</code> and pauses (<code>MStuck</code>) as soon as a triage tries to read <code>u</code>\'s shape.'
    },
    {
      title: '3. Refine the Bool hypothesis into its legal shapes.',
      state: 'u := t (true) ✓  |  u := t(t) (false) ✓  |  other shapes → Bool = false (pruned)',
      html: 'Repeated <code>PureOp.StepHyp</code> refinement inverts the <code>Bool(u)</code> hypothesis by stepping its <code>triage</code>: the first split prunes forks immediately, and refining the stem child prunes non-leaf stems because <code>Bool</code> returns <code>false</code> there, leaving only <code>true</code> (<code>t</code>) and <code>false</code> (<code>t(t)</code>).'
    },
    {
      title: '4. Verify the output type on every surviving branch.',
      state: 'branch 1: Nat(1) = true ✓  |  branch 2: Nat(0) = true ✓  ⇒  ACCEPT',
      html: '<code>PureOp.Check</code> confirms <code>Nat(1) = true</code> on branch 1 and <code>Nat(0) = true</code> on branch 2. Every surviving branch must be closed by a verified handler rule.'
    },
    {
      title: '5. What if a branch fails?',
      state: 'sneaky(t(t)) = t(t)   →   Nat(t(t)) = false   ⇒   REJECT',
      html: 'For <code>sneaky : Bool -&gt; Nat := &#123;b&#125; =&gt; b</code>, branch 2 returns <code>t(t)</code> (<code>false</code>), which fails <code>Nat</code>\'s shape check — the core kernel rejects it immediately instead of trusting unit tests.'
    }
  ]
</script>

<section>
  <h2 id="types"><span class="secnum">Section 4</span>The type system</h2>
  <p>
    Traditional proof assistants put a separate inference-rule engine in C++, OCaml, or Haskell
    outside the language. Disp's trusted core (<a href="https://github.com/libdither/disp/blob/main/core/kernel.disp" target="_blank" rel="noopener">core/kernel.disp</a>,
    ~800 lines; minimal flat-store reference <a href="https://github.com/libdither/disp/blob/main/core/min_kernel.disp" target="_blank" rel="noopener">core/min_kernel.disp</a>;
    formal spec in <a href="{base}/docs/TYPE_SYSTEM.pdf" data-sveltekit-reload target="_blank" rel="noopener">TYPE_SYSTEM.pdf</a>)
    is written in disp and mechanically proved sound in both Lean 4 and Rocq 9:
    <strong>it runs your program on symbolic unknowns and checks an explicit effect-tree proof.</strong>
  </p>

  <h3 id="evaluator-map">4.1 · Running code on unknowns</h3>
  <p>
    To check <code>bool_to_nat : Bool -&gt; Nat</code> from Section 1, the untrusted certificate
    generator (<code>lib/prover/auto.disp</code>) searches for a proof script, and the tiny
    trusted core (<code>core/kernel.disp</code>) verifies every step on a symbolic stand-in for
    "some <code>Bool</code>". Step through what happens:
  </p>
  <TraceWidget
    title="Inside one typecheck"
    codeTitle="bool_to_nat : Bool -> Nat"
    intro="An untrusted searcher proposes proof steps; the small verified core replays them on a symbolic tree machine."
    frames={checkFrames}
  />
  <p>
    Every type in disp falls into one of two shapes:
  </p>
  <ul>
    <li>
      <strong>Raw predicates (<code>T(v) -&gt; Bool</code>):</strong> Any ordinary boolean function
      works as a type — including <code>Nat</code>, <code>Bool</code>, <code>Unit</code>,
      <code>List(Nat)</code>, and <code>Refine(A, p)</code>. Calling <code>Nat(3)</code> returns
      <code>true</code> directly.
    </li>
    <li>
      <strong>Core type formers:</strong> <code>Eq(a, b)</code> checks structural equality with
      leaf witness <code>qed</code>; <code>Sigma</code> is sealed with <code>seal</code> and
      sequences pair checks through <code>and_then</code>; and <code>Pi</code>,
      <code>Universe</code>, and <code>W</code> emit three floor effect requests
      (<code>TyOp.Forall</code>, <code>TyOp.InUniv</code>, <code>TyOp.InW</code>). For example,
      <code>(Nat -&gt; Nat)(succ)</code> produces a <code>TyOp.Forall</code> request to check every
      natural input. <code>accepts(Nat -&gt; Nat, succ)</code> searches for a proof and returns
      <code>true</code> when the kernel verifies it. A <code>false</code> result can also mean the
      search reached its depth or step limit.
    </li>
  </ul>
  <Deep title="How the verified core stays sound (and how it is proved)">
    <p>
      The proof verifier is built from eight composable algebraic-effect families
      (<code>PureOp</code>, <code>PiOp</code>, <code>UnivOp</code>, <code>IndOp</code>,
      <code>WOp</code>, <code>TreeRecOp</code>, <code>WRecOp</code>, and opt-in
      <code>IntensionalOp</code>) over a 19-op <code>ProofOp</code> union. Stacking subsets of
      handlers gives explicit capability rows (<code>ROW_PURE</code>, <code>ROW_BASE</code>,
      <code>ROW_DATA</code>, <code>ROW_IND</code>, <code>ROW_FULL</code>, <code>ROW_ELIM</code>,
      <code>ROW_HYBRID</code>, <code>ROW_INTENSIONAL</code>) so a module can opt into only the
      logical strength it needs.
    </p>
    <p>
      Inside <code>core/sym_machine.disp</code>, concrete values are unforgeable stems
      <code>t(x)</code> while symbolic expressions use tagged <code>Val</code> variants
      (<code>VStem</code>, <code>VFork</code>, <code>VSym</code>, <code>VEq1</code>). User
      combinators can never forge a <code>Val.VSym</code> handle or bypass the symbolic machine's
      environment views (<code>LSubst</code>, <code>LMemo</code>, <code>LPred</code>,
      <code>LEq</code>, <code>LNeq</code>, <code>LPi</code>, <code>LUniv</code>,
      <code>LRec</code>, <code>LW</code>, <code>LTyped</code>, <code>LValid</code>).
    </p>
    <p>
      The core engine is op-agnostic and enforces one iron rule: <code>eff_pure(_)</code>
      <strong>never closes a goal</strong>. Every branch must terminate in a verified handler rule.
      Soundness is proved directly on the <strong>actual exported binary trees</strong> of
      <code>core/kernel.disp</code> (hash-pinned in <code>core/kernel.lock.json</code>; see
      <a href="{base}/status/">Status</a> for live sizes) and the standalone minimal reference kernel
      <code>core/min_kernel.disp</code> (re-checked by two standalone C11 checkers in
      <a href="https://github.com/libdither/disp/blob/main/core/chk/README.md" target="_blank" rel="noopener">core/chk/</a>)
      in two independent proof assistants:
    </p>
    <ul>
      <li>
        <strong>Lean 4</strong> (<code>core/lean/Spec.lean</code> … <code>Proofs.lean</code> —
        zero <code>sorry</code>, zero extra axioms) and <strong>Rocq 9</strong>
        (<code>core/rocq/Spec.v</code> … <code>Proofs.v</code> — zero <code>Admitted</code>, all
        theorems closed under the global context). Run both end-to-end with
        <code>./core/verify.sh --strict</code>.
      </li>
      <li>
        <strong>Zero trust in proof search:</strong> <code>lib/prover/auto.disp</code> (and
        domain generators like <code>lib/logics/cubical.disp</code>) can be arbitrarily clever or
        buggy — every generated <code>Eff</code> certificate is replayed by the pinned
        <code>t0-root</code> verifier <code>check_cert</code> in <code>core/kernel.disp</code>.
      </li>
    </ul>
  </Deep>
  <Deep title="Where disp sits among other type traditions">
    <table>
      <thead>
        <tr><th>Tradition</th><th>What T is</th><th>How v : T is established</th></tr>
      </thead>
      <tbody>
        <tr><td>Set theory</td><td>a set</td><td>primitive membership <span class="math">v ∈ T</span></td></tr>
        <tr><td>Martin-Löf (Lean, Rocq, Agda)</td><td>a syntactic type</td><td>a derivation <span class="math">Γ ⊢ v : T</span> in a host-language kernel</td></tr>
        <tr><td>NuPRL</td><td>a predicate over untyped λ-terms</td><td>tactics over opaque λ-terms (observed only by running)</td></tr>
        <tr><td><strong>disp</strong></td><td>a predicate or sealed wait-closure tree</td><td>untrusted cert search replayed by a small Lean/Rocq-verified core inside disp</td></tr>
      </tbody>
    </table>
    <p>
      Like NuPRL, disp starts from untyped computation and defines types by behavior rather than a
      fixed syntax of typed terms. The difference is tree calculus: because programs are data any
      program can inspect, the checker, cert-generators, and optimizer inhabit the exact same
      universe as user code.
    </p>
  </Deep>

  <h3 id="dependent-refine">4.2 · Refinements, dependent types, and W-types</h3>
  <p>
    Ordinary types tell you the rough shape of a value ("a number"). Disp's types can state
    arbitrary computable invariants about values, and return types can depend on runtime inputs:
  </p>
  <ul>
    <li>
      <strong><code>Refine(A, pred)</code></strong> narrows <code>A</code> to values where
      <code>pred(x)</code> returns <code>true</code> (e.g. non-zero numbers, sorted lists, valid
      indices).
    </li>
    <li>
      <strong>Dependent functions <code>&#123;n : Nat&#125; -&gt; B(n)</code></strong> let the
      output type compute from the argument <code>n</code>.
    </li>
    <li>
      <strong>Dependent pairs <code>Sigma(A, &#123;x&#125; =&gt; B(x))</code></strong> bundle a
      value <code>x</code> with a second value (or proof) whose type depends on <code>x</code>
      (used by <code>PartialFn</code> in §4.3).
    </li>
    <li>
      <strong>Well-founded trees <code>W(A, B)</code></strong> (built with <code>sup(a, f)</code>)
      encode general inductive data like <code>WList</code> and free monads directly inside the
      verified core (detailed in <a href="{base}/docs/TYPE_SYSTEM.pdf" data-sveltekit-reload target="_blank" rel="noopener">TYPE_SYSTEM.pdf</a>).
    </li>
  </ul>
  <p>The example below exercises <code>Refine</code> and dependent <code>&#123;n : Nat&#125; -&gt; ...</code>:</p>
  <Code
    code={samples['types-dependent'].code}
    runnable
    context={samples['types-dependent'].context}
    verifyTypes={samples['types-dependent'].verifyTypes}
    breakIt={samples['types-dependent'].breakIt}
  />

  <h3 id="totality">4.3 · Totality and recursion</h3>
  <p>
    If a proof-capable language allowed arbitrary infinite loops under <code>-&gt;</code>, a
    non-terminating function could falsely claim to return anything — even <code>Empty</code> (a
    contradiction). So total functions (<code>-&gt;</code>) must be
    <strong>structurally decreasing</strong>: every recursive call must pass a strictly smaller
    sub-tree of the guarded parameter (such as <code>nat_pred(n)</code> or <code>xs.tail</code>,
    checked by <code>IndOp.App</code> in <code>core/kernel.disp</code>).
  </p>
  <p>
    When an algorithm does not shrink structurally on its data (like dividing by two in
    <code>log2_go</code>), you keep totality by threading an explicit <code>fuel : Nat</code>
    budget. <code>PartialFn(A, B)</code> is shorthand for
    <code>Nat -&gt; A -&gt; Sigma(Bool, &#123;ok&#125; =&gt; if (ok) &#123; B &#125; else &#123; Unit &#125;)</code>:
    it recurses structurally on <code>fuel</code>, returns <code>pair(true, result)</code> when it
    finishes and <code>pair(false, unit)</code> if fuel runs out, and stays 100% total so it can
    never forge a proof. Hit <strong>Break it</strong> to watch the kernel catch an infinite loop:
  </p>
  <Code
    code={samples['types-totality'].code}
    runnable
    context={samples['types-totality'].context}
    verifyTypes={samples['types-totality'].verifyTypes}
    breakIt={samples['types-totality'].breakIt}
  />

  <h3 id="polymorphism">4.4 · Polymorphism and opacity</h3>
  <p>
    Because every value is a binary tree at runtime, what stops a generic function
    <code>&#123;A : Type&#125; -&gt; A -&gt; A</code> from peeking at its argument with
    <code>is_fork</code> and behaving differently for numbers vs booleans?
  </p>
  <p>
    <strong>Opacity under standard profiles &amp; erased polymorphism.</strong> Under the standard
    non-intensional checker profiles (<code>ROW_BASE</code> through <code>ROW_FULL</code>, without
    opt-in <code>Cap.Intensional</code>), checking an explicit polymorphic parameter
    <code>&#123;A : Type&#125; -&gt; ...</code> records abstract <code>LUniv</code> /
    <code>LTyped</code> facts without any shape-splitting rule on values of type <code>A</code>, so
    triage, application, and shape inspection on <code>x : A</code> get stuck and fail. Under those
    profiles, polymorphic code can pass <code>x</code> along, put it in a pair, or hand it to a
    callback rather than cracking it open (relational parametricity properties are proved per
    program rather than assumed globally). To omit runtime type arguments while keeping
    <code>x : A</code> opaque under the same <code>LPi</code> rules, use Curry-style erased
    polymorphism <code>ErasedForall(&#123;A&#125; =&gt; A -&gt; A)</code> (or
    <code>ErasedForall_1</code> for <code>Type_1</code>): the kernel instantiates <code>A</code>
    bidirectionally from the call spine with zero runtime type-argument passing. The older
    <code>[A, B] -&gt; ...</code> (<code>Implicit</code>) form stays available for value-indexed
    GADTs (instantiating to <code>Any</code>):
  </p>
  <Code
    code={samples['types-poly'].code}
    runnable
    context={samples['types-poly'].context}
    verifyTypes={samples['types-poly'].verifyTypes}
    breakIt={samples['types-poly'].breakIt}
  />
  <Code
    code={samples['erased-poly'].code}
    runnable
    context={samples['erased-poly'].context}
    verifyTypes={samples['erased-poly'].verifyTypes}
    breakIt={samples['erased-poly'].breakIt}
  />
  <Aside title="Universe levels without paradoxes.">
    <p>
      <code>Type</code> is an alias for <code>Type_0</code>, which inhabits <code>Type_1</code>,
      which inhabits <code>Type_2</code> (stratified cumulative universes). Self-containment
      (<code>Type_0 : Type_0</code>) is rejected by the kernel's disjoint predicate check and
      <code>UnivOp</code> level ordering.
    </p>
  </Aside>
</section>
