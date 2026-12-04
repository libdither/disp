<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Deep from '../Deep.svelte'
  import Gloss from '../Gloss.svelte'
  import Code from '../Code.svelte'
  import { samples } from '../code-samples'
</script>

<section>
  <h2 id="proofs-opt"><span class="secnum">Section 5</span>Proofs &amp; verified rewrites</h2>
  <p>
    Checking that a function returns a <code>Nat</code> is useful. Checking that two completely
    different implementations — a crystal-clear slow specification and a hand-tuned fast loop —
    produce the <em>exact same answer on every input</em> is the real payoff of disp.
  </p>

  <h3 id="eq-induction">5.1 · Equality and induction</h3>
  <p>
    Under Curry–Howard (propositions as types), a mathematical statement is a type and a proof is a
    checked value inhabiting that type. In disp, <code>Eq(a, b)</code> is inhabited by the leaf
    <code>t</code> whenever the evaluator can establish that <code>a</code> and <code>b</code> are
    equal (by reduction, finite case splitting, or assumed equalities in scope).
  </p>
  <p>
    For infinite types like <code>Nat</code> or <code>List</code>, <strong>induction is just
    structural recursion</strong>. When your proof calls itself on <code>nat_pred(n)</code>, the
    kernel's termination layer supplies the induction hypothesis for <code>n - 1</code>, installs
    that equality into the evaluator, and verifies the step case:
  </p>
  <Code
    code={samples['proofs'].code}
    runnable
    context={samples['proofs'].context}
    verifyTypes={samples['proofs'].verifyTypes}
    breakIt={samples['proofs'].breakIt}
    lesson={samples['proofs'].lesson}
  />
  <p>
    Two small helpers matter when proofs grow beyond one line:
  </p>
  <ul>
    <li>
      <strong><code>as(T, pf)</code></strong> (or inline <code>(pf : T)</code>) is a
      <Gloss tip="a runtime identity that verifies pf : T once (memoized) and exposes T as a reusable assumption at the call site">cut</Gloss>:
      it checks a helper lemma <code>pf : T</code> once and makes its equality available in a bigger
      proof without re-inlining the lemma's whole body.
    </li>
    <li>
      <strong><code>seq(proof_step, rest)</code></strong> forces <code>proof_step</code> before
      returning <code>rest</code>, preventing the eager <code>K</code> combinator from dropping a
      lemma call whose result is just <code>t</code>.
    </li>
  </ul>

  <h3 id="guards-opt">5.2 · Guards and verified .opt.disp swaps</h3>
  <p>
    In most codebases, optimizing a readable function means deleting the readable version and
    hoping your tests catch regressions. Disp separates <strong>what a function means</strong> from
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
    lesson={samples['verified-opt'].lesson}
  />
  <p>
    Hit <strong>Break it</strong> above: even with a valid-looking recursive proof skeleton, the
    guard rejects <code>len_buggy</code> on the spot. In the standard library, the same mechanism
    backs verified 4× speedups in <code>lib/nat.opt.disp</code> and <code>lib/list.opt.disp</code>
    — and extends via <code>path_guard</code> and <code>iso_guard</code> to swaps that change
    internal data representations (for example unary <code>Nat</code> ↔ binary <code>BinNat</code>
    or difference lists).
  </p>
  <p>
    Want to write one yourself? Try
    <a href="{base}/playground/?lesson=y8-verified-opt">Lesson 8: Verified Optimizations</a> in the
    Playground and compare the step counts of the spec vs the optimized version live.
  </p>

  <h3 id="search">5.3 · Refutation and search</h3>
  <p>
    What if you do not have a proof yet — or you want a program to <em>search</em> for a faster
    implementation before asking the kernel to prove it? That is what the claim and stream library
    (<code>lib/claim.disp</code>, <code>lib/trees.disp</code>) is for.
  </p>
  <p>
    A <strong>claim</strong> is a plain boolean test <code>&#123;witness, challenge&#125; =&gt; Bool</code>.
    <code>Claim.honest</code> walks <code>Trees.all</code> (every binary tree, smallest first)
    looking for a failing challenge up to a step budget. It returns <code>Verdict.refuted(c)</code>
    with a concrete counterexample, or <code>"Open"</code> when the budget runs out (which proves
    nothing!). <code>Claim.cegis</code>
    (<Gloss tip="counterexample-guided inductive synthesis: keep every challenge that broke an earlier candidate and test it first on the next one">counterexample-guided search</Gloss>)
    remembers every refuting challenge so wrong candidates fail in microseconds:
  </p>
  <Code
    code={samples['search'].code}
    runnable
    context={samples['search'].context}
    verifyTypes={samples['search'].verifyTypes}
  />
  <p>
    Notice how the two halves fit together: <strong>search and refutation</strong> quickly eliminate
    broken candidates and propose promising ones; <strong>the evaluator-map kernel and
    guards</strong> certify the winner for <em>all</em> inputs, turning <code>"Open"</code> into a
    machine-checked guarantee.
  </p>
  <Deep title="Lenses, Dialectica, and why no checker can prove itself sound">
    <p>
      In <code>lib/claim.disp</code>, a map between two claims is a <strong>lens</strong>
      (<code>Lens.new(fwd, back)</code>): witnesses move forward, challenges pull back, and the law
      <code>Lens.holds</code> says every counterexample to the target pulls back to a
      counterexample to the source — the morphism of de Paiva's Dialectica categories.
    </p>
    <p>
      Why does disp anchor its kernel soundness externally in Lean 4 and Rocq 9 instead of proving
      its own checker completely inside itself? By <strong>Löb's theorem</strong>, no consistent
      checker can prove its own soundness: cashing "this checker accepts <code>p</code>" into truth
      from inside the same checker would violate consistency (see
      <code>research/LOB_AND_CURRY.md</code>). External proofs anchor the base seed
      <code>T_0</code>, and the bootstrap chain propagates trust upward.
    </p>
  </Deep>
</section>
