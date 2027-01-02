<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Deep from '../Deep.svelte'
  import Gloss from '../Gloss.svelte'
  import Code from '../Code.svelte'
  import TreeVis from '$lib/components/TreeVis.svelte'
  import SkiTour from '../SkiTour.svelte'
  import { samples } from '../code-samples'

  const labPresets = [
    { expr: 'not false', tip: 'Booleans are the two smallest trees (true = t, false = t t); not is one triage: the F rule reads the argument\'s shape and picks a branch.' },
    { expr: 'K x y', tip: 'Any name that isn\'t a known definition parses as a named leaf — a free variable, drawn as a fruit. K keeps x and discards y; watch y drop.' },
    { expr: 'S f g x', tip: 'The S rule on paper: x is shared between f and g, giving (f x)(g x). Free variables have no shape, so the result is stuck — a symbolic normal form.' },
    { expr: 't (t a b) c (t t)', tip: 'The F rule in the raw: the argument t t is a stem, so it flies to branch b and hands it the stem\'s child; the a and c branches are pruned.' },
    { expr: 'S K K (t t)', tip: 'S K K is the identity, assembled from S and K: the S rule duplicates the argument, then two K rules collapse it back out.' },
    { expr: 'S K K (S K K (t t))', tip: 'Two identities, nested. Try the parallel toggle here: independent redexes fire in the same round, and confluence promises the same answer.' }
  ]
</script>

<section>
  <h2 id="trees"><span class="secnum">Section 3</span>One leaf, five rules</h2>
  <p>
    Everything you saw in Sections 1 and 2 — numbers, lists, records, lambdas, tests, and the type
    checker itself — compiles down to a single data structure: a binary tree built from one symbol,
    the leaf <code>t</code>. There are no bytecode opcodes, no ASTs at runtime, and no separate
    reflection API.
  </p>

  <h3 id="tree-shapes">3.1 · Everything is a binary tree</h3>
  <p>
    In <Gloss tip="introduced by Barry Jay (2021): a combinatory calculus over unlabelled binary trees that is both Turing-complete and able to inspect tree shapes directly">tree calculus</Gloss>,
    every finished value is one of three shapes:
  </p>
  <p class="math-block">t (leaf) &nbsp;·&nbsp; t(u) (stem) &nbsp;·&nbsp; t(u, v) (fork)</p>
  <p>
    Standard data types are just conventions over those three shapes: <code>true</code> and
    <code>0</code> and <code>[]</code> are all the leaf <code>t</code>; <code>false</code> is the
    stem <code>t(t)</code>; a pair <code>pair(a, b)</code> is the fork <code>t(a, b)</code>; a
    natural number <code>succ(n)</code> is the fork <code>t(t, n)</code>; and a list cell
    <code>cons(h, tl)</code> is <code>t(h, tl)</code>.
  </p>
  <Code
    code={samples['trees'].code}
    runnable
    context={samples['trees'].context}
    verifyTypes={samples['trees'].verifyTypes}
  />
  <p>
    Look at the last line: <code>shape_of(not) = "fork"</code>. In the λ-calculus (or JavaScript,
    Rust, Haskell, Lean), a function is a black box — you can call it, but you cannot look at its
    shape without a separate compiler macro or quoting layer. In disp, a function <em>is</em> a
    tree, so any program can inspect it directly.
  </p>
  <Aside title="Wait — if true, 0, and [] are all t, does Nat(true) return true?">
    <p>
      Yes! Values in disp carry no hidden runtime type tag: <code>true</code>, <code>0</code>, and
      <code>[]</code> are literally the same leaf <code>t</code>. Structural predicates like
      <code>Nat</code> and <code>Bool</code> describe tree shapes, while <code>data</code> and
      <code>Enum</code> attach explicit constructor tags so distinct constructors do not collide.
    </p>
  </Aside>

  <h3 id="five-rules">3.2 · The five rules and triage</h3>
  <p>
    Trees never reduce on their own; reduction only happens when you apply one tree <code>f</code>
    to another tree <code>x</code>. Five rules decide the result from the shape of <code>f</code> —
    and for the fifth rule, from the shape of <code>x</code>. (Homepage diagrams draw solid dots
    for <code>t</code>, open rings for application, and dashed branches for dropped subtrees; hover
    titles also show Barry Jay's <code>△</code> notation.) The badge letters (<code>L</code>,
    <code>s</code>, <code>K</code>, <code>S</code>, <code>F</code>) match the amber labels shown on
    ready redexes in the lab below:
  </p>
  <table>
    <thead><tr><th>Shape of f</th><th>Shape of x</th><th>Result</th><th>Rule (lab badge)</th></tr></thead>
    <tbody>
      <tr><td><code>t</code></td><td>any</td><td><code>t(x)</code></td><td><strong>L</strong> — leaf → stem</td></tr>
      <tr><td><code>t(u)</code></td><td>any</td><td><code>t(u, x)</code></td><td><strong>s</strong> — stem → fork</td></tr>
      <tr><td><code>t(t, b)</code></td><td>any</td><td><code>b</code></td><td><strong>K</strong> — drop <code>x</code>, return <code>b</code></td></tr>
      <tr><td><code>t(t(c), b)</code></td><td>any</td><td><code>c(x)(b(x))</code></td><td><strong>S</strong> — share <code>x</code> across <code>c</code> and <code>b</code></td></tr>
      <tr><td><code>t(t(c, d), b)</code></td><td><code>t</code></td><td><code>c</code></td><td rowspan="3"><strong>F (triage)</strong> — branch on <code>x</code>'s shape</td></tr>
      <tr><td></td><td><code>t(u)</code></td><td><code>d(u)</code></td></tr>
      <tr><td></td><td><code>t(u, v)</code></td><td><code>b(u, v)</code></td></tr>
    </tbody>
  </table>
  <p>
    Rules 1 and 2 build data. Rules 3 and 4 (<code>K</code> and <code>S</code>) give you full
    Turing-complete computation. Rule 5 —
    <Gloss tip="the F rule: t(t(on_leaf, on_stem), on_fork)(x) inspects whether x is a leaf, stem, or fork and unpacks its children in one step">triage</Gloss>
    — is the rule that makes reflection possible: it inspects the argument's shape and unpacks its
    children in a single reduction step. <code>if</code>, <code>pair_fst</code>,
    <code>nat_pred</code>, and <code>tree_eq</code> are all built out of triage.
  </p>
  <p>
    Step through the lab below (space plays/pauses, ←/→ steps one rule at a time; note that this
    mini-lab accepts shorthand space-separated tree notation like <code>S f g x</code> for
    <code>S(f, g, x)</code>). Watch the amber badge on the next
    <Gloss tip="a reducible application where one of the five rules is ready to fire">redex</Gloss>
    and see pruned subtrees drop off. Toggle <em>parallel</em> to watch independent redexes fire
    simultaneously, or turn <em>nature</em> off for a plain node diagram.
  </p>
  <TreeVis variant="lab" presets={labPresets} exprs={[labPresets[0].expr]} height={330} />

  <h3 id="ski">3.3 · How lambdas become trees</h3>
  <p>
    You write readable functions with named parameters like <code>&#123;f, x, y&#125; =&gt; f(y, x)</code>,
    yet the runtime has no variables at all. At compile time, disp removes every binder inside-out
    using <strong>bracket abstraction</strong> (rewriting variables into <code>S</code>,
    <code>K</code>, and <code>I</code>, which are just tiny <code>t</code>-trees). The guided viewer
    below walks through that exact compilation and then runs the resulting tree:
  </p>
  <SkiTour />
  <Deep title="The bracket-abstraction rules & compiler optimizations">
    <p>
      Writing <span class="math">[x].M</span> for "abstract <code>x</code> out of <code>M</code>":
    </p>
    <table>
      <thead><tr><th>When M is…</th><th>Then [x].M =</th><th>Why</th></tr></thead>
      <tbody>
        <tr><td><code>x</code> not free in <code>M</code></td><td><code>K(M)</code></td><td><code>K(M)(v) = M</code></td></tr>
        <tr><td><code>x</code> itself</td><td><code>I</code></td><td><code>I(v) = v</code></td></tr>
        <tr><td><code>N(P)</code></td><td><code>S([x].N, [x].P)</code></td><td>route <code>v</code> into both halves</td></tr>
      </tbody>
    </table>
    <p>
      The compiler (<code>lib/frontend/bracket.disp</code>) also applies
      <Gloss tip={'simplifying {x} => f(x) to f when x does not appear in f'}>η-reduction</Gloss>
      (<code>[x].N(x) = N</code>) and K-composition
      (<code>S(K(p), K(q))</code> → <code>K(p(q))</code>), which shrink compiled trees without changing their
      behavior. For eager recursion without built-in VM loops, <code>lib/prelude.disp</code> freezes
      self-application in a passive fork using <code>wait</code> and <code>fix</code> (see the
      <a href="{base}/playground/?lesson=t6-recursion">Recursion lesson</a> in the Playground).
    </p>
  </Deep>

  <h3 id="hash-consing">3.4 · Sharing trees and checking equality</h3>
  <p>
    When the evaluator builds a pair, it looks for the same children in a table.
    Reusing an existing pair gives it the same integer ID. This is called
    <Gloss tip="Store a tree once and reuse it wherever the same shape occurs">hash-consing</Gloss>.
  </p>
  <p>
    Equal IDs give <code>test</code>, <code>==</code> and the type checker a quick answer.
    The native table has limited space, so two copies of a tree can also have different
    IDs. The evaluator can still compare the children to decide equality.
  </p>
  <Aside title="Want to build algorithms from scratch in raw trees?">
    <p>
      Track 1 of the <a href="{base}/playground/?lesson=t1-leaf">Playground Guide</a> walks you
      through building booleans, numbers, recursion, and O(n) vs O(n²) list reverse from nothing
      but <code>t</code> and the five rules.
    </p>
  </Aside>
</section>
