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
    Everything else in the repository builds on the same small verified core
    (<code>core/kernel.disp</code>, alongside the minimal flat-store reference kernel
    <code>core/min_kernel.disp</code>) and binary-tree substrate with zero custom runtime opcodes:
  </p>
  <table class="two-col">
    <thead>
      <tr><th>Area</th><th>What is implemented</th></tr>
    </thead>
    <tbody>
      <tr>
        <td><strong>Algebraic effects &amp; <code>Early</code></strong></td>
        <td>
          <code>core/eff.disp</code> and <code>lib/early.disp</code> provide free-monad effects
          (<code>Effect.new</code> / <code>Effect.idx</code>, <code>x &lt;- op</code> do-notation,
          <code>+</code> schema unions with generated <code>Prism</code> / <code>Equiv</code>
          transport, composable <code>Handler.deep</code> / <code>Handler.state</code>) plus
          <code>Early.run</code> unifying <code>let?</code>, <code>unless</code>, and scoped
          <code>return</code>.
        </td>
      </tr>
      <tr>
        <td><strong>Resources, worlds &amp; equality</strong></td>
        <td>
          <code>lib/meta/resources.disp</code> (bounded-cost and pre/post stateful protocols),
          <code>lib/hott/worlds.disp</code> (decidable equality &amp; finite types),
          <code>lib/meta/guarded.disp</code> (guarded recursion), and <code>lib/eq.disp</code> /
          <code>lib/hott/cubical.disp</code> / <code>lib/logics/cubical.disp</code> (Leibniz
          <code>Id</code>, observational <code>ObsPath</code> / <code>PathFn</code>, setoids,
          <code>Equiv</code>/<code>coe</code>, and two-point <code>PathI</code> over
          <code>Interval := Bool</code>), all verified directly by <code>core/kernel.disp</code>.
        </td>
      </tr>
      <tr>
        <td><strong>Multi-syntax engine &amp; bidirectional lenses</strong></td>
        <td>
          <code>lib/syntax/</code> implements a lossless concrete syntax tree (preserving comments
          and formatting), a progressive grammar VM compiled to <code>syn_engine.wasm</code>,
          <code>#syntax "..."</code> custom frontends (14 expression syntaxes), and
          kernel-verified bidirectional syntax lenses (<code>lens_kernel.wasm</code>) — live in the
          <a href="{base}/playground/">Playground</a> and
          <a href="{base}/playground/projection/">Projection Workbench</a>.
        </td>
      </tr>
      <tr>
        <td><strong>Optimizing the optimizer</strong></td>
        <td>
          <code>lib/search/trial.disp</code> runs a bounded search.
          <code>lib/legacy_compiler/flywheel/recursive.disp</code> uses it to learn which compiler passes
          to try. A new strategy has to recover the verified results on functions kept
          out of training and save enough search time to repay its discovery cost.
        </td>
      </tr>
      <tr>
        <td><strong>Evidence and rollback</strong></td>
        <td>
          <code>lib/legacy_compiler/flywheel/archive.disp</code> identifies experiments by content.
          <code>bin/disp evolve</code> can build a successor, check its executable and
          compare it with its parent. The parent remains available for rollback.
        </td>
      </tr>
      <tr>
        <td><strong>Running disp</strong></td>
        <td>
          <code>boot/disp-boot/</code> builds the first compiler. Disp can then rebuild
          itself as a standalone Linux x86-64 program. The browser runs the same frontend
          using a WebAssembly tree evaluator. Explore other reduction strategies on the
          <a href="{base}/evaluators/">Evaluators</a> page.
        </td>
      </tr>
    </tbody>
  </table>

  <Deep title="Bonus: refutation, CEGIS search, and why soundness is anchored externally">
    <p>
      Before proving an optimization equivalent, you can also <em>search</em> for counterexamples
      over every binary tree (<code>lib/meta/claim.disp</code>, <code>lib/data/trees.disp</code>; design notes
      in <a href="https://github.com/libdither/disp/blob/main/research/CLAIMS_OVER_TREES.md" target="_blank" rel="noopener">CLAIMS_OVER_TREES.md</a>,
      full walkthrough in <a href="https://github.com/libdither/disp/blob/main/GRADUAL.disp" target="_blank" rel="noopener">GRADUAL.disp</a>).
      All four modules support checked <code>open use</code> as well as fast raw bootstrap imports; this
      demo loads them raw so it runs instantaneously in the browser:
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
      own soundness (<a href="https://github.com/libdither/disp/blob/main/research/LOB_AND_CURRY.md" target="_blank" rel="noopener">research/LOB_AND_CURRY.md</a>).
      Exporting the exact binary trees of <code>core/kernel.disp</code> and
      <code>core/min_kernel.disp</code> into <code>core/lean/</code> and <code>core/rocq/</code>
      (<code>./core/verify.sh --strict</code>, <code>./core/verify_min.sh --strict</code>) gives the
      external anchor directly.
    </p>
  </Deep>

  <h3 id="whats-open">7.2 · What is still open</h3>
  <p>
    The long-term goal in
    <a href="https://github.com/libdither/disp/blob/main/GOALS.md" target="_blank" rel="noopener">GOALS.md</a>
    is a self-improving optimizer that derives fast, formally verified low-level code from
    specifications alone. The <a href="{base}/compare/">comparison wiki</a> grades disp against
    neighboring languages on five axes, and <a href="{base}/status/">Status</a> tracks live
    benchmarks and trust graphs. Open frontiers today:
  </p>
  <ul>
    <li>
      <strong>Scaling synthesis beyond first-order fragments:</strong> widening optimization
      search from first-order / WebAssembly functions and <code>.opt.disp</code> rewrites to
      general higher-order programs, learning new ways to propose candidates, and discovering new
      practice specs automatically.
    </li>
    <li>
      <strong>Closing the remaining verification &amp; equality gaps:</strong> extending standalone C11
      re-checking (<a href="https://github.com/libdither/disp/blob/main/core/chk/README.md" target="_blank" rel="noopener">core/chk/</a>)
      and certified fast-checker refinement (verifying faster checkers inside disp against the
      minimal core) to cover the full production frontend, verifying native ELF64 linking and
      runtime beyond individual lowered views, and deciding whether to add a primitive cubical
      interval beyond library-encoded observational/setoid paths.
    </li>
    <li>
      <strong>Shrinking the Rust bootstrap.</strong> The first build still uses a second
      frontend written in Rust. A smaller tree reader could let disp take over parsing earlier.
    </li>
  </ul>

  <h3 id="cheatsheet">7.3 · Quick reference</h3>
  <table class="two-col">
    <thead>
      <tr><th>Form</th><th>Meaning</th></tr>
    </thead>
    <tbody>
      <tr><td><code>x := e</code> / <code>let x := e</code></td><td>Exported definition / file-private definition</td></tr>
      <tr><td><code>raw x := e</code></td><td>Per-item raw marker (exposed on <code>use raw</code>, still checked on <code>use</code>)</td></tr>
      <tr><td><code>x : T := e</code></td><td>Kernel-checked type annotation (verified on <code>use</code>)</td></tr>
      <tr><td><code>x :: T := e</code></td><td>Unchecked doc-only annotation (avoid in checked modules)</td></tr>
      <tr><td><code>&#123;x : A&#125; -&gt; B :=&gt; body</code></td><td>Bind named params from signature directly into <code>body</code></td></tr>
      <tr><td><code>rec f : T := ...</code></td><td>Structurally decreasing recursion (use <code>PartialFn</code> for fuel-indexed recursion)</td></tr>
      <tr><td><code>impl Type &#123; m := ... &#125;</code></td><td>Scoped method namespace enabling <code>val.m(...)</code> dot calls</td></tr>
      <tr><td><code>&#123;x, y&#125; =&gt; body</code></td><td>Curried value lambda (compiles away via bracket abstraction)</td></tr>
      <tr><td><code>A -&gt; B</code> / <code>&#123;x : A&#125; -&gt; B</code></td><td>Function type / dependent Pi type</td></tr>
      <tr><td><code>ErasedForall(&#123;A&#125; =&gt; T)</code></td><td>Curry-style erased polymorphism (zero runtime type arg; keeps <code>A</code> opaque under standard profiles)</td></tr>
      <tr><td><code>[A, B] -&gt; T</code></td><td>Implicit type parameters (<code>Implicit</code>, for value-indexed GADTs)</td></tr>
      <tr><td><code>Record &#123; x : Nat; y : Nat &#125;</code></td><td>Anonymous record schema with zero-overhead static <code>.field</code> projection</td></tr>
      <tr><td><code>expr?</code> / <code>let (a, b) := expr?</code></td><td>Short-circuiting error unwrap for <code>Option</code>/<code>Result</code> and raw <code>("Ok", v)</code> pairs</td></tr>
      <tr><td><code>data T := A | B(x : Nat)</code></td><td>Algebraic sum type with checked constructors and eliminator</td></tr>
      <tr><td><code>Effect.idx("E", &lt; Op : A -&gt; B &gt;)</code></td><td>Algebraic effect declaration (compose with <code>+</code>, bind with <code>x &lt;- op</code>, handle via <code>Handler</code> / <code>Early.run</code>)</td></tr>
      <tr><td><code>match x &#123; A =&gt; ... &#125;</code> / <code>if let</code></td><td>Pattern match on variants, tree shapes (<code>Leaf</code>/<code>Stem</code>/<code>Fork</code>), or nested tuples</td></tr>
      <tr><td><code>if (c) &#123; a &#125; else &#123; b &#125;</code></td><td>Conditional expression (both branches braced; parens optional)</td></tr>
      <tr><td><code>+</code>, <code>-</code>, <code>*</code>, <code>==</code>, <code>&amp;&amp;</code>, <code>||</code>, <code>|&gt;</code>, <code>++</code></td><td>Arithmetic, tree equality, short-circuit booleans, pipe (<code>x |&gt; f</code> = <code>f(x)</code>), list append</td></tr>
      <tr><td><code>unit</code> / <code>qed</code></td><td>Readable leaf aliases for <code>Unit</code> values and <code>Eq</code> proofs</td></tr>
      <tr><td><code>test a = b</code></td><td>Compile-time hash-cons equality assertion</td></tr>
      <tr><td><code>a == b</code> / <code>Eq(a, b)</code></td><td>Runtime boolean tree equality / type of equality proofs (witnessed by <code>qed</code>)</td></tr>
      <tr><td><code>(e : T)</code> / <code>as(T, e)</code></td><td>Memoized inline type cut</td></tr>
      <tr><td><code>f : T := e by pf</code></td><td>Attach an explicit proof term or tactic block to a checked declaration</td></tr>
      <tr><td><code>f : A -&gt; B keeps R =&gt; S := e</code></td><td>Attach a checked relational law (e.g. non-interference) to a function</td></tr>
      <tr><td><code>guard(fn_equiv_guard(A)) f : ...</code></td><td>Lock <code>f</code> so rebinds require a verified equivalence proof</td></tr>
      <tr><td><code>given &#123; x : T &#125;</code> / <code>use "f" &#123; x := v &#125;</code></td><td>Hermetic module parameter and caller-supplied fill</td></tr>
      <tr><td><code>open use "f.disp"</code> / <code>open use raw "f.disp"</code></td><td>Checked hermetic import / unchecked raw import</td></tr>
    </tbody>
  </table>

  <h3 id="further-reading">7.4 · Further reading</h3>
  <Aside title="Primary docs & next stops.">
    <p>
      <strong>Hands-on exercises:</strong> <a href="{base}/playground/?lesson=t1-leaf">Playground Guide</a> (Track 1: raw trees → algorithms; Track 2: type theory → verified rewrites).<br />
      <strong>Core specs &amp; proofs:</strong>
      <a href="{base}/docs/SYNTAX.pdf" data-sveltekit-reload target="_blank" rel="noopener">SYNTAX.pdf</a> (grammar),
      <a href="{base}/docs/TYPE_SYSTEM.pdf" data-sveltekit-reload target="_blank" rel="noopener">TYPE_SYSTEM.pdf</a> (type system &amp; 10-tier extensions),
      <a href="https://github.com/libdither/disp/blob/main/core/kernel.disp" target="_blank" rel="noopener">core/kernel.disp</a> &amp;
      <a href="https://github.com/libdither/disp/blob/main/core/min_kernel.disp" target="_blank" rel="noopener">core/min_kernel.disp</a> (verified cores),
      <a href="https://github.com/libdither/disp/blob/main/core/chk/README.md" target="_blank" rel="noopener">core/chk/</a> (standalone C11 checkers),
      <a href="https://github.com/libdither/disp/blob/main/core/lean/Spec.lean" target="_blank" rel="noopener">core/lean/Spec.lean</a>.<br />
      <strong>Design &amp; research:</strong>
      <a href="https://github.com/libdither/disp/blob/main/FOUNDATIONS.md" target="_blank" rel="noopener">FOUNDATIONS.md</a> (lineage &amp; open bets),
      <a href="https://github.com/libdither/disp/blob/main/TYPE_SYSTEM_GOALS.md" target="_blank" rel="noopener">TYPE_SYSTEM_GOALS.md</a> (five design checks),
      <a href="{base}/docs/research/THE_NATURE_OF_ABSTRACTION.pdf" data-sveltekit-reload target="_blank" rel="noopener">The Nature of Abstraction (PDF)</a>,
      <a href="https://github.com/libdither/disp/blob/main/research/LOB_AND_CURRY.md" target="_blank" rel="noopener">LOB_AND_CURRY.md</a>,
      <a href="https://github.com/libdither/disp/blob/main/research/CLAIMS_OVER_TREES.md" target="_blank" rel="noopener">CLAIMS_OVER_TREES.md</a>,
      <a href="https://github.com/libdither/disp/blob/main/GRADUAL.disp" target="_blank" rel="noopener">GRADUAL.disp</a>.<br />
      <strong>Status, evaluators &amp; comparisons:</strong>
      <a href="{base}/status/">Status &amp; Benchmarks</a> ·
      <a href="{base}/evaluators/">Evaluators</a> ·
      <a href="{base}/compare/">Language Comparison Wiki</a>.
    </p>
  </Aside>

  <Deep title="Key research references">
    <ol class="refs">
      <li><strong>Jay, B.</strong> (2021). <a href="https://github.com/barry-jay-personal/tree-calculus" target="_blank" rel="noopener"><em>Reflective Programs in Tree Calculus</em></a>. The tree calculus substrate underneath disp.</li>
      <li><strong>Gordon, M., Milner, R., &amp; Wadsworth, C. P.</strong> (1979). <em>Edinburgh LCF</em>, LNCS 78. The small-trusted-kernel discipline.</li>
      <li><strong>Constable, R. L., et al.</strong> (1986). <em>Implementing Mathematics with the Nuprl Proof Development System</em>. Computational type theory: types as predicates over untyped terms.</li>
      <li><strong>Martin-Löf, P.</strong> (1984). <em>Intuitionistic Type Theory</em>. Dependent functions, dependent pairs, and equality.</li>
      <li><strong>Reynolds, J. C.</strong> (1983). <em>Types, abstraction and parametric polymorphism</em>. Parametricity and representation independence.</li>
      <li><strong>Plotkin, G., &amp; Pretnar, M.</strong> (2009). <em>Handlers of Algebraic Effects</em>. Composable effect handlers powering <code>core/kernel.disp</code> and <code>Early</code>.</li>
      <li><strong>Cohen, C., Coquand, T., Huber, S., &amp; Mörtberg, A.</strong> (2018). <a href="https://arxiv.org/abs/1611.02108" target="_blank" rel="noopener"><em>Cubical Type Theory</em></a>. Computational univalence and path types.</li>
      <li><strong>Curry, H. B., &amp; Feys, R.</strong> (1958). <em>Combinatory Logic, Vol. I</em>. Combinators and bracket abstraction.</li>
    </ol>
  </Deep>

  <p class="provenance-foot">
    Tutorial examples on this page are regions of <code>lib/tests/by_example.test.disp</code> (run
    by <code>bin/disp test</code> and synced to <code>README.md</code> via
    <code>scripts/sync-examples.py</code>); standalone demos (§2.2's anonymous records/<code>?</code>
    and effects, §4.4's <code>ErasedForall</code>, §6.2's loophole check) and all
    <em>Break it</em> samples live in <code>website/src/lib/learn/code-samples.ts</code> and are
    checked by <code>npm --prefix website run validate:learn</code>.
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
