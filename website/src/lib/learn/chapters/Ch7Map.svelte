<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Deep from '../Deep.svelte'
  import Code from '../Code.svelte'
  import { samples } from '../code-samples'
</script>

<section>
  <h2 id="landscape"><span class="secnum">Section 7</span>Wider landscape &amp; reference</h2>

  <h3 id="beyond-basics">7.1 · What else runs today</h3>
  <p>
    Everything else in the repository builds on the same 4-field evaluator and binary-tree substrate
    with zero custom runtime opcodes:
  </p>
  <table class="two-col">
    <thead>
      <tr><th>Area</th><th>What is implemented</th></tr>
    </thead>
    <tbody>
      <tr>
        <td><strong>Resource &amp; effect types</strong></td>
        <td>
          <code>lib/ext/resources.disp</code> threads usage counts and protocols through the
          evaluator's <code>ext</code> slot for linear/affine functions (<code>LinearFn</code>,
          <code>AffineFn</code>), stateful effects (<code>EffectPi</code>), and step-capped
          functions (<code>BoundedPi</code>).
        </td>
      </tr>
      <tr>
        <td><strong>Type worlds</strong></td>
        <td>
          <code>lib/worlds/</code> defines stricter sub-universes (<code>TotalType</code>,
          <code>PureType</code>, <code>LinearType</code>, <code>FinType</code>,
          <code>SetType</code>) on the same kernel.
        </td>
      </tr>
      <tr>
        <td><strong>Cubical equality</strong></td>
        <td>
          <code>lib/ext/cubical.disp</code> adds path equality (<code>Path</code>, giving function
          extensionality) and transport across equivalent representations.
        </td>
      </tr>
      <tr>
        <td><strong>User-definable syntax</strong></td>
        <td>
          <code>lib/syntax/</code> implements 14 expression syntaxes (Disp, Haskell, Rust, Python,
          Scheme, Elixir, ML, and more) over one shared core — with 6 live views you can switch
          between in the <a href="{base}/playground/">Playground</a>.
        </td>
      </tr>
      <tr>
        <td><strong>Optimizer flywheel</strong></td>
        <td>
          <code>lib/wasm/</code>, <code>lib/search/</code>, and <code>evaluators/wasm-eval/</code>
          pair kernel-certified <code>Nat ↔ U64</code> views, representation swaps (difference
          lists, binary naturals), rewrite search, and a Wasm interpreter/JIT.
        </td>
      </tr>
      <tr>
        <td><strong>Five evaluator backends</strong></td>
        <td>
          TypeScript, native/WASM Rust (<code>rust-eager</code>), Wasm-eval, and experimental
          interaction-net evaluators (<code>rust-ic-net</code>, <code>rust-ic-strands</code>),
          cross-checked byte for byte behind one ABI (<a href="{base}/evaluators/">Evaluators</a>).
        </td>
      </tr>
    </tbody>
  </table>

  <Deep title="Bonus: refutation, CEGIS search, and why soundness is anchored externally">
    <p>
      Before proving an optimization equivalent, you can also <em>search</em> for counterexamples
      over every binary tree (<code>lib/claim.disp</code>, <code>lib/trees.disp</code>). Note that
      the stream/claim layer loads via <code>use raw</code> (it sits below the kernel) and uses raw
      boolean predicates like <code>NatP</code> and <code>BoolP</code>, so this block runs without
      <code>verifyTypes</code>:
    </p>
    <Code
      code={samples['search'].code}
      runnable
      context={samples['search'].context}
      verifyTypes={samples['search'].verifyTypes}
    />
    <p>
      <code>Claim.honest</code> returns <code>Verdict.refuted(c)</code> with a concrete
      counterexample or <code>"Open"</code> when the budget runs out (which proves nothing).
      <code>Claim.cegis</code> remembers earlier counterexamples so wrong candidates fail fast.
    </p>
    <p>
      Why anchor kernel soundness externally in Lean 4 and Rocq 9 instead of proving the checker
      sound inside itself? By <strong>Löb's theorem</strong>, no consistent checker can prove its
      own soundness (<code>research/LOB_AND_CURRY.md</code>). External proofs anchor the base seed
      <code>T_0</code>, and the bootstrap chain propagates trust upward.
    </p>
  </Deep>

  <h3 id="whats-open">7.2 · What is still open</h3>
  <p>
    The long-term goal in
    <a href="https://github.com/libdither/disp/blob/main/GOALS.md" target="_blank" rel="noopener">GOALS.md</a>
    is a self-improving optimizer that derives fast, formally verified low-level code from
    specifications alone. The <a href="{base}/compare/">comparison wiki</a> grades disp against
    neighboring languages on five axes. Open frontiers today:
  </p>
  <ul>
    <li>
      <strong>Weaning optimization off external LLMs:</strong> moving from LLM-assisted rewrites to
      a local library compressor (discovering reusable helpers automatically), proof-producing
      e-graphs, and guided search (<code>lib/wasm/fo_compiler.disp</code> &amp; <code>evaluators/wasm-eval/flywheel/</code>).
    </li>
    <li>
      <strong>Extending external proofs:</strong> extending the Lean 4 and Rocq 9 soundness proofs
      beyond the core evaluator-map formers to cover cubical extensions, mutual ADT positivity, and
      the trusted-former registry.
    </li>
    <li>
      <strong>Native frontend bootstrap:</strong> replacing the TypeScript host parser/elaborator
      with the self-hosted syntax layer so the entire toolchain lives inside disp.
    </li>
  </ul>

  <h3 id="cheatsheet">7.3 · Quick reference</h3>
  <table class="two-col">
    <thead>
      <tr><th>Form</th><th>Meaning</th></tr>
    </thead>
    <tbody>
      <tr><td><code>x := e</code> / <code>let x := e</code></td><td>Exported definition / file-private definition</td></tr>
      <tr><td><code>x : T := e</code></td><td>Kernel-checked type annotation (verified on <code>use</code>)</td></tr>
      <tr><td><code>x :: T := e</code></td><td>Unchecked doc-only annotation (avoid in checked modules)</td></tr>
      <tr><td><code>&#123;x : A&#125; -&gt; B :=&gt; body</code></td><td>Bind named params from signature directly into <code>body</code></td></tr>
      <tr><td><code>rec f : T := ...</code></td><td>Recursive definition (must decrease structurally unless <code>PartialFn</code>)</td></tr>
      <tr><td><code>&#123;x, y&#125; =&gt; body</code></td><td>Curried value lambda (compiles away via bracket abstraction)</td></tr>
      <tr><td><code>A -&gt; B</code> / <code>&#123;x : A&#125; -&gt; B</code></td><td>Function type / dependent Pi type</td></tr>
      <tr><td><code>[A, B] -&gt; T</code></td><td>Erased implicit type parameters (<code>Implicit</code>)</td></tr>
      <tr><td><code>data T := A | B(x : Nat)</code></td><td>Algebraic sum type with checked constructors and eliminator</td></tr>
      <tr><td><code>match x &#123; A =&gt; ... &#125;</code> / <code>if let</code></td><td>Pattern match on tagged variants</td></tr>
      <tr><td><code>test a = b</code></td><td>Compile-time hash-cons equality assertion</td></tr>
      <tr><td><code>a == b</code> / <code>Eq(a, b)</code></td><td>Runtime boolean tree equality / type of equality proofs (witnessed by <code>t</code>)</td></tr>
      <tr><td><code>(e : T)</code> / <code>as(T, e)</code></td><td>Memoized inline type cut</td></tr>
      <tr><td><code>guard(fn_equiv_guard(A)) f : ...</code></td><td>Lock <code>f</code> so rebinds require a verified equivalence proof</td></tr>
      <tr><td><code>open use "f.disp"</code> / <code>open use raw "f.disp"</code></td><td>Checked hermetic import / unchecked raw import</td></tr>
    </tbody>
  </table>

  <h3 id="further-reading">7.4 · Further reading</h3>
  <Aside title="Primary docs & next stops.">
    <p>
      <strong>Hands-on exercises:</strong> <a href="{base}/playground/?lesson=t1-leaf">Playground Guide</a> (Track 1: raw trees → algorithms; Track 2: type theory → verified rewrites).<br />
      <strong>Authoritative specs:</strong>
      <a href="{base}/docs/SYNTAX.pdf" data-sveltekit-reload target="_blank" rel="noopener">SYNTAX.pdf</a> (grammar),
      <a href="{base}/docs/TYPE_SYSTEM.pdf" data-sveltekit-reload target="_blank" rel="noopener">TYPE_SYSTEM.pdf</a> (evaluator-map kernel),
      <a href="https://github.com/libdither/disp/blob/main/FOUNDATIONS.md" target="_blank" rel="noopener">FOUNDATIONS.md</a> (historical lineage &amp; open questions).<br />
      <strong>Evaluators &amp; comparisons:</strong>
      <a href="{base}/evaluators/">Evaluators</a> · <a href="{base}/compare/">Language Comparison Wiki</a>.
    </p>
  </Aside>

  <Deep title="Key research references">
    <ol class="refs">
      <li><strong>Jay, B.</strong> (2021). <a href="https://github.com/barry-jay-personal/tree-calculus" target="_blank" rel="noopener"><em>Reflective Programs in Tree Calculus</em></a>. The tree calculus substrate underneath disp.</li>
      <li><strong>Gordon, M., Milner, R., &amp; Wadsworth, C. P.</strong> (1979). <em>Edinburgh LCF</em>, LNCS 78. The small-trusted-kernel discipline.</li>
      <li><strong>Constable, R. L., et al.</strong> (1986). <em>Implementing Mathematics with the Nuprl Proof Development System</em>. Computational type theory: types as predicates over untyped terms.</li>
      <li><strong>Martin-Löf, P.</strong> (1984). <em>Intuitionistic Type Theory</em>. Dependent functions, dependent pairs, and equality.</li>
      <li><strong>Reynolds, J. C.</strong> (1983). <em>Types, abstraction and parametric polymorphism</em>. Parametricity and representation independence.</li>
      <li><strong>Cohen, C., Coquand, T., Huber, S., &amp; Mörtberg, A.</strong> (2018). <a href="https://arxiv.org/abs/1611.02108" target="_blank" rel="noopener"><em>Cubical Type Theory</em></a>. Computational univalence and path types.</li>
      <li><strong>Curry, H. B., &amp; Feys, R.</strong> (1958). <em>Combinatory Logic, Vol. I</em>. Combinators and bracket abstraction.</li>
    </ol>
  </Deep>

  <p class="provenance-foot">
    Tutorial examples on this page are regions of <code>lib/tests/by_example.test.disp</code> (run
    by <code>npm test</code> and synced to <code>README.md</code> via
    <code>scripts/sync-examples.py</code>); §6.2's loophole demo and all <em>Break it</em> samples
    live in <code>website/src/lib/learn/code-samples.ts</code> and are checked by
    <code>npm --prefix website run validate:learn</code>.
  </p>
</section>

<style>
  .refs {
    padding-left: 1.4rem;
    font-size: 0.9rem;
  }
  .refs li {
    margin-bottom: 0.5rem;
    color: var(--fg-muted);
  }
  .provenance-foot {
    margin-top: 2rem;
    padding-top: 1rem;
    border-top: 1px solid var(--border);
    color: var(--fg-faint);
    font-size: 0.82rem;
  }
</style>
