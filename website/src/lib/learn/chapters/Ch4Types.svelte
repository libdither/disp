<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Deep from '../Deep.svelte'
  import Code from '../Code.svelte'
  import TraceWidget, { type Frame } from '../TraceWidget.svelte'
  import { samples } from '../code-samples'

  const checkFrames: Frame[] = [
    {
      title: '1. Start with a symbolic unknown.',
      state: 'env: u : Bool   (unforgeable handle)',
      html: 'To check <code>bool_to_nat : Bool -&gt; Nat</code>, the evaluator creates an unforgeable symbolic handle <code>u</code> and installs <code>Bool</code>\'s assumption layer on the evaluator.'
    },
    {
      title: '2. Run the body on the unknown.',
      state: 'eval: if (u) { 1 } else { 0 }   →   triage(..., u)',
      html: 'The evaluator runs <code>if (u) &#123; 1 &#125; else &#123; 0 &#125;</code> — which is a triage on <code>u</code>.'
    },
    {
      title: '3. Triage triggers a sound split.',
      state: 'branch 1: u := t (true)   |   branch 2: u := t(t) (false)',
      html: 'Because <code>u</code> carries <code>Bool</code>\'s assumption layer, triaging <code>u</code> forks evaluation into the two shapes <code>Bool</code> covers: <code>u := t</code> (<code>true</code>) and <code>u := t(t)</code> (<code>false</code>).'
    },
    {
      title: '4. Check every branch against the return type.',
      state: 'branch 1: 1 : Nat ✓   |   branch 2: 0 : Nat ✓   ⇒   ACCEPT',
      html: 'Branch 1 reduces to <code>1</code> and passes <code>Nat</code>. Branch 2 reduces to <code>0</code> and passes <code>Nat</code>. Both branches succeeded, so the kernel accepts <code>bool_to_nat</code> for every possible <code>Bool</code>.'
    },
    {
      title: '5. What if a branch fails?',
      state: 'sneaky(t(t)) = t(t)   →   Nat(t(t)) = false   ⇒   REJECT',
      html: 'For <code>sneaky : Bool -&gt; Nat := &#123;b&#125; =&gt; b</code>, branch 2 returns <code>t(t)</code> (<code>false</code>), which fails <code>Nat</code>\'s shape check — the kernel rejects it immediately instead of trusting unit tests.'
    }
  ]
</script>

<section>
  <h2 id="types"><span class="secnum">Section 4</span>The type system</h2>
  <p>
    Traditional proof assistants put a separate inference-rule engine in C++, OCaml, or Haskell
    outside the language. Disp's checker is written in disp (<a href="https://github.com/libdither/disp/blob/main/TYPE_SYSTEM_GOALS.md" target="_blank" rel="noopener">TYPE_SYSTEM_GOALS.md</a>,
    <a href="{base}/docs/TYPE_SYSTEM.pdf" data-sveltekit-reload target="_blank" rel="noopener">TYPE_SYSTEM.pdf</a>):
    <strong>it runs your program on symbolic unknowns using the exact same evaluator.</strong>
  </p>

  <h3 id="evaluator-map">4.1 · Running code on unknowns</h3>
  <p>
    To check <code>bool_to_nat : Bool -&gt; Nat</code> from Section 1, disp runs the body on a
    symbolic stand-in for "some <code>Bool</code>". Step through what happens:
  </p>
  <TraceWidget
    title="Inside one typecheck"
    codeTitle="bool_to_nat : Bool -> Nat"
    intro="The kernel runs the tree-calculus evaluator upgraded with one assumption layer per argument."
    frames={checkFrames}
  />
  <p>
    That trace shows the two jobs every type performs. Semantically, a type <code>T</code> defines a
    search for a concrete counterexample (a value or input where <code>v</code> faults); members of
    <code>T</code> are the programs that never fault. Since you cannot test infinitely many inputs
    one by one, every built-in type in <code>lib/kernel/</code> is a callable
    <code>(check, assume)</code> pair written in disp:
  </p>
  <ul>
    <li>
      <strong><code>check</code></strong> tests a candidate value inside the guarded evaluator (step
      4 above — and doubles as a direct boolean test when you call <code>Nat(3)</code> or
      <code>(Nat -&gt; Nat)(succ)</code>).
    </li>
    <li>
      <strong><code>assume</code></strong> is a map <code>Eval -&gt; Eval</code> that upgrades the
      evaluator with sound shortcuts for a symbolic unknown of type <code>T</code> (steps 1 and 3 —
      teaching it that a <code>Bool</code> splits into <code>t</code> and <code>t(t)</code>, or that
      a <code>Nat</code> splits into <code>0</code> and <code>succ(k)</code>).
    </li>
  </ul>
  <p>
    Because there is no closed grammar of types, any ordinary boolean predicate works as a type too
    (the kernel falls back to running it directly and deriving its constructor cases). Built-in
    formers simply carry faster, vetted shortcuts.
  </p>
  <Deep title="How the evaluator-map kernel stays sound (and how it is proved)">
    <p>
      Inside <code>Eval.run</code> (<code>lib/kernel/engine/</code>), every runtime value is boxed
      into a disjoint tag (<code>Conc</code>, <code>StemV</code>, <code>ForkV</code>, or
      <code>Sym</code>). User combinators can only ever build concrete stems and forks — they can
      never forge a <code>Sym</code> unknown handle, so no runtime tag-scanning is needed.
    </p>
    <p>
      An evaluator is a 4-field record (<code>app</code>, <code>resolve</code>, <code>eq</code>,
      <code>ext</code>). Soundness says: <em>if the checker says Yes, no bounded concrete run can
      ever find a counterexample</em>. Because every assumption is a standalone layer
      <code>Eval -&gt; Eval</code>, soundness factors cleanly into one local theorem per layer.
      The core kernel's soundness is independently machine-checked three ways:
    </p>
    <ul>
      <li>
        <strong>Lean 4</strong> (<code>proofs/lean/SoundEval.lean</code> — Init-only, zero
        <code>sorry</code>, zero axioms) and <strong>Rocq 9</strong>
        (<code>proofs/rocq/SoundEval.v</code> — zero axioms, zero <code>Admitted</code>) verify the
        core evaluator-map semantics and the pinned seed kernel <code>T_0</code>
        (<code>seed/seed.disp</code>).
      </li>
      <li>
        A 3-link bootstrap chain connects that external proof to the live kernel:
        <code>T_0</code> checks <code>T_0.5</code> (<code>seed/t05/soundness.disp</code>), which
        checks <code>T_1</code> (<code>lib/kernel/soundness_cert.disp</code>), alongside disp's
        own checked law and exploit-regression suites (<code>lib/kernel/tests/</code>).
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
        <tr><td><strong>disp</strong></td><td>a callable <code>(check, assume)</code> tree program</td><td>self-hosted symbolic evaluation over inspectable binary trees</td></tr>
      </tbody>
    </table>
    <p>
      Like NuPRL, disp starts from untyped computation and defines types by behavior rather than a
      fixed syntax of typed terms. The difference is tree calculus: because programs are data any
      program can inspect, the checker and optimizer inhabit the exact same universe as user code.
    </p>
  </Deep>

  <h3 id="dependent-refine">4.2 · Refinements and dependent types</h3>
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
      value <code>x</code> with a second value (or proof) whose type depends on <code>x</code>.
    </li>
  </ul>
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
    sub-tree of an argument (such as <code>nat_pred(n)</code> or <code>xs.tail</code>, checked
    lexicographically across multi-argument functions).
  </p>
  <p>
    When you genuinely want general recursion that does not shrink structurally (like dividing by
    two in <code>log2_floor</code>), opt in explicitly with <code>PartialFn(A, B)</code>. That
    marks partial correctness clearly in the signature so neither a reader nor a proof can confuse
    it with a total function. In <code>log2_floor</code> below, the inline ascription
    <code>(Nat.halve : Nat -&gt; Nat)</code> tells the checker to treat <code>Nat.halve(n)</code>
    abstractly as a <code>Nat</code> instead of symbolically unfolding its loop body. Hit
    <strong>Break it</strong> to watch the kernel catch an infinite loop:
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
    <strong>Opacity barriers.</strong> When the kernel checks a polymorphic function over an
    abstract <code>A : Type</code>, it seals the symbolic value behind a barrier that refuses
    triage, application, and shape inspection. A polymorphic function can pass <code>x</code> along,
    put it in a pair, or hand it to a caller-supplied callback — never crack it open. Use
    <code>[A, B] -&gt; ...</code> (sugar for erased <code>Implicit</code> quantifiers) when you
    want callers to omit the type arguments at runtime:
  </p>
  <Code
    code={samples['types-poly'].code}
    runnable
    context={samples['types-poly'].context}
    verifyTypes={samples['types-poly'].verifyTypes}
    breakIt={samples['types-poly'].breakIt}
  />
  <Aside title="Universe levels without paradoxes.">
    <p>
      <code>Type</code> is an alias for <code>Type_0</code>, which inhabits <code>Type_1</code>,
      which inhabits <code>Type_2</code> (stratified cumulative universes). Self-containment
      (<code>Type_0 : Type_0</code>) is rejected, and <code>SetType_0</code> marks 0-truncated
      types where proof-irrelevant equality holds cleanly.
    </p>
  </Aside>
</section>
