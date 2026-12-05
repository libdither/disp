<script lang="ts">
  import Aside from '../Aside.svelte'
</script>

<section>
  <h2 id="practice"><span class="secnum">Section 6</span>Writing disp — and using it with agents</h2>
  <p>
    Disp's separation between specs, guards, and fast implementations happens to be a great fit for
    working with coding agents: you do not have to trust an agent's clever low-level rewrite if the
    kernel refuses to load it without a proof. Still, a checker only enforces what you actually ask
    it to check. This section is the field guide to writing disp locally and keeping agent output
    honest.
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
      agent can iterate freely against the compiler, linter, and kernel until everything passes.
    </li>
    <li>
      <strong>You audit the boundary, not every line of triage:</strong> if the spec, guard, and
      imports are clean and the module typechecks via <code>use</code>, the kernel has already
      verified that the implementation matches the spec.
    </li>
  </ol>
  <pre>{`# Day-to-day CLI commands in the repo
npm run disp -- path/to/file.disp             # run tests in a file
scripts/probe.sh 'f : Nat -> Nat := {n} => n' # typecheck a snippet inside a used module
npm run lint                                  # strict linter (catches raw Tree, fix, unused vars)
npm test                                      # full host + disp test suite`}</pre>

  <h3 id="trust-checklist">6.2 · Trust boundaries and review red flags</h3>
  <p>
    When reviewing a PR — written by a human or an agent — these six checks catch almost every way
    a guarantee can quietly disappear:
  </p>
  <table>
    <thead>
      <tr><th>What to check</th><th>Why it matters</th></tr>
    </thead>
    <tbody>
      <tr>
        <td><strong>Root file vs <code>use</code>d module</strong></td>
        <td>
          <code>:</code> annotations in a root file passed straight to <code>src/run.ts</code> (or
          a <code>.test.disp</code> file run directly) are <em>not</em> verified! Only modules
          loaded with <code>use</code> run <code>check_module</code>. To verify a snippet or
          library file, import it via <code>use</code> (or run <code>scripts/probe.sh</code>; on
          this page and in the Playground, <em>Run &amp; check</em> wraps the buffer in a virtual
          <code>use</code>d module for you).
        </td>
      </tr>
      <tr>
        <td><strong><code>use raw</code> vs <code>raw &#123; ... &#125;</code></strong></td>
        <td>
          <code>open use raw "foo.disp"</code> skips typechecking <code>foo.disp</code> entirely.
          By contrast, a <code>raw &#123; ... &#125;</code> block inside a file is still verified
          whenever the file is loaded with normal <code>use</code> — it only tells raw bootstrap
          callers which definitions can load before the kernel exists. Be suspicious if checked
          user code adds <code>use raw</code>.
        </td>
      </tr>
      <tr>
        <td><strong><code>::</code> instead of <code>:</code></strong></td>
        <td>
          A double-colon <code>::</code> is a <strong>doc-only annotation</strong> — parsed for
          readers and never checked by the kernel. Always require single-colon <code>:</code> in
          checked modules (<code>npm run lint:docs</code> flags stray <code>::</code>).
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
        <td><strong><code>PartialFn</code> where you wanted total</strong></td>
        <td>
          <code>PartialFn(A, B)</code> allows non-terminating recursion (so a looping proof could
          inhabit <code>Eq</code>!). Fine for genuinely non-structural algorithms like
          <code>Nat.log2</code>; never acceptable on a proof lemma.
        </td>
      </tr>
      <tr>
        <td><strong>Weakened or removed <code>guard(...)</code></strong></td>
        <td>
          In an optimization PR, the original spec and its <code>guard(...)</code> should stay
          untouched — only the <code>.opt.disp</code> rebind and proof should change.
        </td>
      </tr>
    </tbody>
  </table>

  <h3 id="troubleshooting">6.3 · When the checker says no</h3>
  <p>
    Most kernel rejections fall into four predictable patterns. Knowing them saves hours of guessing
    — and lets you tell an agent the exact fix in one sentence:
  </p>
  <table>
    <thead>
      <tr><th>Rejection symptom</th><th>What happened</th><th>How to fix it</th></tr>
    </thead>
    <tbody>
      <tr>
        <td>Non-decreasing recursion (<code>NonDec</code>)</td>
        <td>A recursive call in a total <code>-&gt;</code> function did not pass a strictly smaller sub-tree.</td>
        <td>Recurse on <code>nat_pred(n)</code> or <code>xs.tail</code>, factor an inner structural helper, or mark the function <code>PartialFn</code> if non-structural.</td>
      </tr>
      <tr>
        <td>Stuck <code>Eq(lhs, rhs)</code></td>
        <td>The evaluator did not split a variable or could not see an intermediate rewrite.</td>
        <td>Branch on the input (<code>if (is_zero(n))</code>), prove the helper identity as a separate lemma, and invoke it via <code>as(T_lemma, pf)(...)</code>.</td>
      </tr>
      <tr>
        <td>Lemma had no effect</td>
        <td>A helper proof returned <code>t</code>, and an unused binding was dropped by the <code>K</code> combinator.</td>
        <td>Sequence the proof explicitly with <code>seq(lemma_call, rest)</code> so the evaluator forces it and installs its equality.</td>
      </tr>
      <tr>
        <td>Opacity wall (<code>Inspect</code> / <code>Apply</code>)</td>
        <td>Code tried to triage, compare, or call an opaque polymorphic value <code>x : A</code> or a <code>Quotient</code>.</td>
        <td>Pass the needed operation as a parameter or use the type's exposed eliminator instead of inspecting raw tree structure.</td>
      </tr>
    </tbody>
  </table>
  <Aside title="Tip for local test runs.">
    <p>
      The native evaluator uses off-heap memory outside Node's JS heap limit, so when running heavy
      local test suites (or asking an agent to iterate on proofs), wrap runs with a timeout and OS
      memory cap (<code>systemd-run --user --scope -p MemoryMax=...</code>) and compare
      <code>--stats</code> step counts rather than wall time.
    </p>
  </Aside>
</section>
