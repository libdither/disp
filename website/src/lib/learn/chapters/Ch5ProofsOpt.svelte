<script lang="ts">
  import { base } from '$app/paths'
  import Gloss from '../Gloss.svelte'
  import Code from '../Code.svelte'
  import { samples } from '../code-samples'
</script>

<section>
  <h2 id="proofs-opt"><span class="secnum">Section 5</span>Proofs &amp; verified rewrites</h2>
  <p>
    Beyond checking input and output types, disp lets you prove that two different implementations —
    a readable specification and a fast loop — return the exact same result on every input, and use
    that proof to guard an in-place replacement.
  </p>

  <h3 id="eq-induction">5.1 · Equality and induction</h3>
  <p>
    Under Curry–Howard (propositions as types), a statement is a type and a proof is a checked value
    inhabiting it. In disp, <code>Eq(a, b)</code> is inhabited by <code>qed</code> (an alias for the
    leaf <code>t</code>) whenever the symbolic machine establishes that <code>a</code> and
    <code>b</code> are equal (by reduction, finite case splitting, or assumed equalities in scope).
  </p>
  <p>
    For infinite types like <code>Nat</code> or <code>List</code>, <strong>induction is just
    structural recursion</strong>. When a proof calls itself on <code>nat_pred(n)</code>, the
    kernel's termination layer installs the induction hypothesis for <code>n - 1</code> as an
    equality in the symbolic evaluator. Because every <code>Eq</code> proof reduces to the same
    leaf <code>qed</code> and the evaluator rewrites under constructors like <code>succ(...)</code>
    automatically, returning <code>add_zero_r(nat_pred(n))</code> directly closes the step case:
  </p>
  <Code
    code={samples['proofs'].code}
    runnable
    context={samples['proofs'].context}
    verifyTypes={samples['proofs'].verifyTypes}
    breakIt={samples['proofs'].breakIt}
  />
  <p>
    Notice the last definition in that block — two small helpers matter as soon as proofs reuse
    earlier lemmas:
  </p>
  <ul>
    <li>
      <strong><code>as(T, pf)</code></strong> (or inline <code>(pf : T)</code>) is a
      <Gloss tip="a runtime identity that verifies pf : T once (memoized) and exposes T as a reusable assumption at the call site">cut</Gloss>:
      it checks a helper lemma <code>pf : T</code> once and exposes its equality at the call site
      without re-inlining the lemma's body.
    </li>
    <li>
      <strong><code>seq(proof_step, rest)</code></strong> forces <code>proof_step</code> before
      returning <code>rest</code>, preventing the eager <code>K</code> combinator from dropping a
      lemma call whose return value is just <code>qed</code>.
    </li>
  </ul>

  <h3 id="guards-opt">5.2 · Guards and verified .opt.disp swaps</h3>
  <p>
    In most codebases, optimizing a readable function means deleting the readable version and
    hoping tests catch regressions. Disp separates <strong>what a function means</strong> from
    <strong>how fast it runs</strong> using <code>guard(...)</code>.
  </p>
  <p>
    Marking a definition with <code>guard(fn_equiv_guard(List(Nat)))</code> locks its name behind a
    contract: anyone may rebind that name later (typically in a sibling <code>.opt.disp</code> file,
    as <code>lib/nat.opt.disp</code> does for <code>lib/nat.disp</code>), <em>only</em> by
    providing <code>&#123; new := fast; proof := pf &#125;</code> whose proof the kernel verifies
    against <code>&#123;xs : List(Nat)&#125; -&gt; Eq(fast(xs), old(xs))</code>.
  </p>
  <Code
    code={samples['verified-opt'].code}
    runnable
    context={samples['verified-opt'].context}
    verifyTypes={samples['verified-opt'].verifyTypes}
    breakIt={samples['verified-opt'].breakIt}
  />
  <p>
    Hit <strong>Break it</strong> above: even with a valid-looking recursive proof skeleton, the
    guard rejects <code>len_buggy</code> on the spot. In the standard library, the same mechanism
    backs verified speedups — over 4× fewer evaluation steps for <code>Nat.add</code> and
    <code>Nat.dbl</code> in <code>lib/nat.opt.disp</code>, plus single-triage loops in
    <code>lib/list.opt.disp</code>.
  </p>
  <p>
    The same guard pattern extends via <code>path_guard</code> and <code>iso_guard</code> to swaps
    that change internal representations (such as unary <code>Nat</code> ↔ binary
    <code>BinNat</code> or difference lists), and via certified guards (<code>BindCert</code>) so
    staged trait modules like <code>lib/traits/monad.disp</code> keep checked proofs across
    specialized implementations.
  </p>
  <p>
    Want to write one yourself? Try
    <a href="{base}/playground/?lesson=y8-verified-opt">Lesson 8: Verified Optimizations</a> in the
    Playground and compare the step counts of the spec vs the optimized version live.
  </p>
</section>
