<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Deep from '../Deep.svelte'

  const formatDef = (text: string): string =>
    text
      .replaceAll('&', '&amp;')
      .replaceAll('<', '&lt;')
      .replaceAll('>', '&gt;')
      .replace(/`([^`]+)`/g, '<code>$1</code>')

  const glossary: [string, string][] = [
    ['Tree calculus', 'Five rewrite rules over binary trees built from one leaf `t`. Turing-complete and natively reflective: any program can inspect the shape of any other value.'],
    ['Triage (F rule)', 'The fifth rule: `t(t(on_leaf, on_stem), on_fork)(x)` branches on whether `x` is a leaf, stem, or fork and unpacks its children in one step.'],
    ['Bracket abstraction', 'The compile-time pass that removes lambda variables `{x} => ...`, turning them into `S`, `K`, and `I` trees.'],
    ['Hash-consing', 'Storing every distinct tree shape once with an integer ID, making structural equality (`==` and `test`) an O(1) comparison.'],
    ['Evaluator-map kernel', 'Disp\'s self-hosted type checker (`lib/kernel/`): types are callable `(check, assume)` pairs where `assume : Eval -> Eval` adds sound symbolic shortcuts to the evaluator.'],
    ['Cut — as(T, f)', 'A runtime identity that checks `f : T` once (memoized) and exposes `T` as an assumption where `f` is called.'],
    ['Guard', 'A declaration contract (`guard(fn_equiv_guard(...))`) that only allows rebinding a name when accompanied by a kernel-checked equivalence proof.'],
    ['Claim / CEGIS', 'A runnable `{witness, challenge} => Bool` test (`lib/claim.disp`) paired with counterexample-guided search (`Claim.cegis`) that remembers failing inputs to filter candidates fast.'],
    ['Type world', 'A sub-universe (`TotalType`, `PureType`, `LinearType`, `FinType`, `SetType`) restricting what types and effects are allowed inside a module.']
  ]
</script>

<section>
  <h2 id="landscape"><span class="secnum">Section 7</span>Wider landscape &amp; reference</h2>

  <h3 id="beyond-basics">7.1 · What else runs today</h3>
  <p>
    Once you are comfortable with Sections 1–6, the rest of the repository builds directly on the
    same 4-field evaluator and tree substrate — nothing adds magic opcodes to the runtime:
  </p>
  <ul>
    <li>
      <strong>Substructural, effect, and cost types (<code>lib/ext/resources.disp</code>):</strong>
      the evaluator's <code>ext</code> slot threads linear/affine usage counts
      (<code>LinearFn</code>, <code>AffineFn</code>), stateful effect protocols
      (<code>EffectPi</code>), sensitivity grades, and step-capped functions
      (<code>BoundedPi</code>).
    </li>
    <li>
      <strong>Type worlds (<code>lib/worlds/</code>):</strong> sub-universes
      (<code>TotalType</code>, <code>PureType</code>, <code>LinearType</code>,
      <code>FinType</code>, <code>SetType</code>) let a file opt into stricter guarantees using the
      same kernel.
    </li>
    <li>
      <strong>Observational &amp; cubical equality (<code>lib/ext/cubical.disp</code>):</strong>
      type-directed <code>Path(T, a, b)</code> (giving function extensionality), computational
      univalence (<code>Glue</code> / <code>ua_line</code>), and <code>Kan.coe</code> transport so
      functions and proofs can move across equivalent representations automatically.
    </li>
    <li>
      <strong>User-definable syntax (<code>lib/syntax/</code>):</strong> disp is designed as a
      "decentralized" language where syntax is a library. Fourteen frontends (Disp, Haskell, Rust,
      Python, Scheme, Elixir, ML, and more) already parse and round-trip transpile through one
      shared core (try switching views in the <a href="{base}/playground/">Playground</a>).
    </li>
    <li>
      <strong>The Wasm optimizer flywheel (<code>lib/wasm/</code>, <code>lib/search/</code>,
      <code>evaluators/wasm-eval/</code>):</strong> kernel-certified <code>Nat ↔ U64</code> views,
      representation swaps (difference lists, binary naturals), Rust <code>egg</code> e-graph
      rewriting, and a graded Wasm interpreter / JIT — all checked against disp specs.
    </li>
    <li>
      <strong>Five evaluator backends (<a href="{base}/evaluators/">Evaluators</a>):</strong> eager
      TypeScript, native/WASM Rust (<code>rust-eager</code>), Wasm-eval, and experimental
      interaction-net evaluators (<code>rust-ic-net</code>, <code>rust-ic-strands</code>), all
      cross-checked byte for byte behind one ABI.
    </li>
  </ul>

  <h3 id="whats-open">7.2 · What is still open</h3>
  <p>
    The long-term goal in
    <a href="https://github.com/libdither/disp/blob/main/GOALS.md" target="_blank" rel="noopener">GOALS.md</a>
    is a self-improving optimizer that derives fast, formally verified low-level code from
    specifications alone. The <a href="{base}/compare/">comparison wiki</a> grades disp honestly
    against neighboring languages on five axes. The main open frontiers today:
  </p>
  <ul>
    <li>
      <strong>Weaning optimization off external LLMs:</strong> moving from LLM-assisted rewrites to
      a local Wake–Sleep library compressor, proof-producing e-graphs, and guided search
      (<code>FLYWHEEL_PLAN.md</code>).
    </li>
    <li>
      <strong>Extending external proofs:</strong> the Lean 4 and Rocq 9 soundness proofs cover the
      core evaluator-map type formers; extending them to cover cubical <code>Glue</code>/<code>S1</code>,
      mutual ADT positivity, and the trusted-former registry is ongoing.
    </li>
    <li>
      <strong>Native frontend bootstrap:</strong> replacing the TypeScript host parser/elaborator
      with the self-hosted syntax layer so the entire toolchain lives inside disp.
    </li>
  </ul>

  <h3 id="cheatsheet">7.3 · Quick reference</h3>
  <table>
    <thead>
      <tr><th>Form</th><th>Meaning</th></tr>
    </thead>
    <tbody>
      <tr><td><code>x := e</code> / <code>let x := e</code></td><td>Exported definition / file-private definition</td></tr>
      <tr><td><code>x : T := e</code></td><td>Kernel-checked type annotation (verified when <code>use</code>d)</td></tr>
      <tr><td><code>x :: T := e</code></td><td>Unchecked doc-only annotation (avoid in checked modules)</td></tr>
      <tr><td><code>&#123;x : A&#125; -&gt; B :=&gt; body</code></td><td>Bind named params from signature directly into <code>body</code></td></tr>
      <tr><td><code>rec f : T := ...</code></td><td>Recursive definition (must decrease structurally unless <code>PartialFn</code>)</td></tr>
      <tr><td><code>&#123;x, y&#125; =&gt; body</code></td><td>Curried value lambda (compiles away via bracket abstraction)</td></tr>
      <tr><td><code>A -&gt; B</code> / <code>&#123;x : A&#125; -&gt; B</code></td><td>Function type / dependent Pi type</td></tr>
      <tr><td><code>[A, B] -&gt; T</code></td><td>Erased implicit type parameters (<code>Implicit</code>)</td></tr>
      <tr><td><code>test a = b</code></td><td>Compile-time hash-cons equality assertion</td></tr>
      <tr><td><code>a == b</code> / <code>Eq(a, b)</code></td><td>Runtime boolean tree equality / type of equality proofs (witnessed by <code>t</code>)</td></tr>
      <tr><td><code>(e : T)</code> / <code>as(T, e)</code></td><td>Memoized inline type cut</td></tr>
      <tr><td><code>guard(fn_equiv_guard(A)) f : ...</code></td><td>Lock <code>f</code> so rebinds require a verified equivalence proof</td></tr>
      <tr><td><code>open use "f.disp"</code> / <code>open use raw "f.disp"</code></td><td>Checked hermetic import / unchecked raw import</td></tr>
    </tbody>
  </table>

  <h3 id="glossary">7.4 · Glossary &amp; further reading</h3>
  <dl>
    {#each glossary as [term, def]}
      <dt>{term}</dt>
      <dd>{@html formatDef(def)}</dd>
    {/each}
  </dl>

  <Aside title="Primary docs & next stops.">
    <p>
      <strong>Hands-on exercises:</strong> <a href="{base}/playground/?lesson=t1-leaf">Playground Guide</a> (Track 1: raw trees → algorithms; Track 2: type theory → verified rewrites).<br />
      <strong>Authoritative specs:</strong>
      <a href="https://github.com/libdither/disp/blob/main/SYNTAX.typ" target="_blank" rel="noopener">SYNTAX.typ</a> (grammar),
      <a href="https://github.com/libdither/disp/blob/main/TYPE_SYSTEM.typ" target="_blank" rel="noopener">TYPE_SYSTEM.typ</a> (evaluator-map kernel),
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
</section>

<style>
  dl {
    font-size: 0.94rem;
  }
  dt {
    font-weight: 650;
    color: var(--g2);
    margin-top: 0.9rem;
    font-family: var(--font-mono);
    font-size: 0.86rem;
  }
  dd {
    margin: 0.15rem 0 0 0;
    color: var(--fg-muted);
  }
  .refs {
    padding-left: 1.4rem;
    font-size: 0.9rem;
  }
  .refs li {
    margin-bottom: 0.5rem;
    color: var(--fg-muted);
  }
</style>
