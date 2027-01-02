<script lang="ts">
  import Code from '../Code.svelte'
  import { samples } from '../code-samples'
</script>

<section>
  <h2 id="practice"><span class="secnum">Section 6</span>Writing disp — and using it with agents</h2>
  <p>
    Agents can write the fast code and proofs; the kernel will not load an optimization without a
    checked proof. You still decide what gets checked — a checker only enforces the boundary you
    give it.
  </p>

  <h3 id="agent-loop">6.1 · The Spec → Agent → Kernel loop</h3>
  <p>
    A practical division of labor when building a module in disp:
  </p>
  <ol>
    <li>
      <strong>You write (or carefully review) the contract:</strong> the exported
      <code>:</code> type signatures, any <code>Refine</code> invariants, the readable reference
      implementation protected with <code>guard(fn_equiv_guard(...))</code>, and a few concrete
      <code>test</code> cases as sanity checks.
    </li>
    <li>
      <strong>The agent writes the fast code and the proofs:</strong> single-triage loops in
      <code>.opt.disp</code>, helper lemmas via <code>as(T, pf)</code>, and inductive proofs. The
      agent can iterate against the compiler, linter, and kernel until everything passes.
    </li>
    <li>
      <strong>You audit the boundary, not every line of triage:</strong> if the spec, guard, and
      imports are clean and the module typechecks via <code>use</code>, the kernel has already
      verified that the implementation matches the spec.
    </li>
  </ol>
  <pre>{`# Run tests in a single file (add --verify to also check annotations in the root file)
bin/disp test --verify --profile path/to/file.test.disp

# Check a snippet with the standard surface imported
scripts/probe.sh 'f : Nat -> Nat := {n} => n'

# Check documentation annotations and tuple / pair-chain lints across the library
bin/disp lint --strict --docs core lib
bin/disp lint --strict --rules=no-nested-pair-ctor,prefer-tuple,no-pair-chain core lib

# Build the compiler and compare two self-builds
scripts/bootstrap.sh --verify-fixpoint`}</pre>

  <h3 id="trust-checklist">6.2 · Trust boundaries and review red flags</h3>
  <p>
    Before reading the checklist, click <strong>See loopholes pass</strong> below to watch two
    broken definitions load with zero kernel errors — one using unchecked <code>::</code> and one
    weakened to <code>Tree -&gt; Tree</code>:
  </p>
  <Code
    code={samples['trust-redflag'].code}
    runnable
    context={samples['trust-redflag'].context}
    verifyTypes={samples['trust-redflag'].verifyTypes}
    breakIt={samples['trust-redflag'].breakIt}
  />
  <p>
    When reviewing a PR — written by a human or an agent — check these six things:
  </p>
  <table class="two-col">
    <thead>
      <tr><th>What to check</th><th>Why it matters</th></tr>
    </thead>
    <tbody>
      <tr>
        <td><strong>Root file vs module loaded via <code>use</code></strong></td>
        <td>
          <code>bin/disp test</code> checks ordinary imports. Add <code>--verify</code> to
          check the annotations in the test file itself. <code>run</code> and <code>build</code>
          check the entry module by default. For a snippet, use <code>scripts/probe.sh</code>
          or choose <em>Run &amp; check</em> in the Playground.
        </td>
      </tr>
      <tr>
        <td><strong><code>use raw</code> vs per-item <code>raw</code></strong></td>
        <td>
          <code>open use raw "foo.disp"</code> skips typechecking <code>foo.disp</code> entirely.
          By contrast, a per-item <code>raw f := ...</code> marker inside a file is still verified
          whenever the file is loaded with normal <code>use</code> — it only marks definitions
          visible when another module imports the file raw during bootstrap. Be suspicious if
          checked user code adds <code>use raw</code>.
        </td>
      </tr>
      <tr>
        <td><strong><code>::</code> or missing <code>:</code></strong></td>
        <td>
          Double-colon <code>::</code> is a <strong>doc-only annotation</strong> — parsed for
          readers and never checked by the kernel. Always require single-colon <code>:</code> on
          checked exports. Use <code>bin/disp lint --strict --docs core lib</code> to flag
          documentation annotations in checked modules.
        </td>
      </tr>
      <tr>
        <td><strong><code>Tree</code> or <code>Any</code> weakening</strong></td>
        <td>
          Widening a signature from <code>Nat -&gt; Nat</code> to <code>Tree -&gt; Tree</code> or
          <code>Any</code> makes the checker accept almost anything. The strict linter flags raw
          <code>Tree</code> in checked code (<code>no-tree-type</code>); audit any
          <code>// lint-allow(...)</code> comment.
        </td>
      </tr>
      <tr>
        <td><strong><code>--raw</code> or provenance bypasses</strong></td>
        <td>
          <code>bin/disp run</code> and <code>bin/disp build</code> verify the entry module by
          default against the locked core (<code>core/kernel.lock.json</code>). Passing
          <code>--raw</code> skips entry-module checking (<code>lib/frontend/program.disp</code>),
          and uncertified optimization views bypass kernel guards — audit either in a PR.
        </td>
      </tr>
      <tr>
        <td><strong>Weakened or removed <code>guard(...)</code></strong></td>
        <td>
          In an optimization PR, the original spec and its <code>guard(...)</code> should stay
          untouched — only the <code>.opt.disp</code> rebind and proof should change.
          <code>bin/disp lint</code> enforces <code>opt-file-discipline</code> on every
          <code>*.opt.disp</code> file.
        </td>
      </tr>
    </tbody>
  </table>

  <h3 id="troubleshooting">6.3 · When the checker says no</h3>
  <p>
    Most kernel rejections fall into four predictable patterns, each with a direct fix:
  </p>
  <table>
    <thead>
      <tr><th>Rejection symptom</th><th>What happened</th><th>How to fix it</th></tr>
    </thead>
    <tbody>
      <tr>
        <td>Non-decreasing recursion (e.g. <code>loop(n)</code> inside <code>rec loop : Nat -&gt; ...</code>)</td>
        <td>A recursive call in a total <code>-&gt;</code> function did not pass a strictly smaller sub-tree of the guarded parameter.</td>
        <td>Recurse on <code>nat_pred(n)</code> or <code>xs.tail</code>, factor an inner structural helper, or add an explicit <code>fuel : Nat</code> via <code>PartialFn</code>.</td>
      </tr>
      <tr>
        <td><code>Eq</code> mismatch / stuck symbolic check (e.g. <code>value does not satisfy its declared type</code> on a proof)</td>
        <td>The symbolic machine did not split a variable or could not see an intermediate rewrite.</td>
        <td>Branch explicitly on the input (<code>if (is_zero(n)) &#123; ... &#125;</code>), prove the helper identity as a separate lemma, and invoke it via <code>as(T_lemma, pf)(...)</code>.</td>
      </tr>
      <tr>
        <td>Lemma had no effect (<code>let _ := pf(n)</code> silently ignored)</td>
        <td>A helper proof returned <code>qed</code>, and an unused binding was dropped by the <code>K</code> combinator.</td>
        <td>Sequence the proof explicitly with <code>seq(as(T, pf)(n), rest)</code> (or <code>seq([step1, step2], rest)</code>) so the symbolic machine forces it and installs its equality.</td>
      </tr>
      <tr>
        <td>Opacity wall / abstract <code>A : Type</code> (e.g. <code>is_fork(x)</code> on <code>x : A</code>)</td>
        <td>Code tried to triage, compare, or call an opaque polymorphic value <code>x : A</code> under a standard (non-intensional) checker profile (recorded via <code>LUniv</code> / <code>LTyped</code> with no shape-splitting rule).</td>
        <td>Pass the needed operation as a parameter or use the type's exposed eliminator instead of inspecting raw tree structure.</td>
      </tr>
    </tbody>
  </table>
</section>
