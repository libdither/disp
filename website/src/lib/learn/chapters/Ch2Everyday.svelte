<script lang="ts">
  import { base } from '$app/paths'
  import Aside from '../Aside.svelte'
  import Deep from '../Deep.svelte'
  import Code from '../Code.svelte'
  import { samples } from '../code-samples'
</script>

<section>
  <h2 id="everyday"><span class="secnum">Section 2</span>Everyday disp</h2>
  <p>
    The surface grammar fits in one short table; the full specification is compiled to
    <a href="{base}/docs/SYNTAX.pdf" data-sveltekit-reload target="_blank" rel="noopener">SYNTAX.pdf</a>.
  </p>

  <h3 id="syntax-basics">2.1 · Bindings, calls, and tests</h3>
  <pre>{`name := expr                  // exported definition
let helper := expr            // file-private definition
raw name := expr              // per-item bootstrap/raw definition
name : Type := expr           // checked type signature
name : {x : A} -> B :=> body  // :=> binds named params from type
rec f : {n : Nat} -> B :=> …  // rec lets body call f recursively
impl Point { dist := ... }    // method namespace (Point.dist)
{x, y} => body                // curried value lambda
f(a, b)                       // call (same tree as f(a)(b))
xs.map(succ)                  // glued .name(...) passes xs first
val := fallible(x)?           // short-circuit Ok/Some unwrap (works in raw mode too)
x <- effect_op                // algebraic effect bind (do-notation)
test lhs = rhs                // compile-time equality check`}</pre>
  <p>
    Notice the two arrows: fat <code>=&gt;</code> builds a function value; thin <code>-&gt;</code>
    builds a function <em>type</em>. Application always uses parentheses with no space before them
    (<code>f(a, b)</code>, never <code>f a b</code>), and giving fewer arguments partially applies
    the function.
  </p>
  <p>
    Dot projection <code>x.f(a)</code> checks pair fields (<code>.fst</code>/<code>.snd</code>) and
    qualified or type-directed record accessors first, then resolves module-scope functions by name
    (UFCS: <code>xs.map(inc)</code> rewrites to <code>map(xs, inc)</code>, or <code>T.f(x, a)</code>
    when <code>x</code>'s annotated type names <code>T</code>).
  </p>
  <Code
    code={samples['everyday'].code}
    runnable
    context={samples['everyday'].context}
    verifyTypes={samples['everyday'].verifyTypes}
  />
  <p>
    A <code>test lhs = rhs</code> line runs at compile time: both sides reduce to binary trees, and
    if they are not the same tree, the test is reported as failed and the run exits with an error
    (the rest of the file still evaluates so you see every failure at once).
  </p>
  <Deep title="let and test are not keywords">
    <p>
      The only true keywords in disp are <code>use</code>, <code>open</code>, <code>match</code>,
      <code>if</code>, <code>then</code>, and <code>else</code>. At the top level,
      <code>let x := e</code> is a decorated declaration whose head is the library value
      <code>let</code> (marking the binding private), and <code>test</code> is the prelude identity
      function peeled off equation items. Even <code>guard(...)</code> uses the exact same
      decorator mechanism (§5.2).
    </p>
    <p>
      <code>rec</code> and <code>:=&gt;</code> are parser sugar: <code>rec</code> wraps the body in
      <code>fix(&#123;self&#125; =&gt; ...)</code> so the function can refer to itself, and
      <code>:=&gt;</code> turns the leading named parameters of the signature into lambdas so you do
      not have to repeat parameter names.
    </p>
  </Deep>

  <h3 id="data-records">2.2 · Records, sum types, and algebraic effects</h3>
  <p>
    Opening <code>lib/std.disp</code> brings in the verified core plus <code>Record</code>,
    <code>Enum</code>, <code>Eq</code>/<code>Equiv</code>, <code>Ordering</code>,
    <code>Monad</code>, <code>Nat</code>, <code>Bool</code>, <code>Pair</code>, <code>List</code>,
    <code>Option</code> (<code>Some</code> / <code>None</code>), <code>Result</code>
    (<code>Ok</code> / <code>Err</code>), <code>Either</code>, and the <code>Early</code> algebraic
    effect. Methods live in <code>impl Type &#123; ... &#125;</code> blocks
    (<code>Nat.checked_sub</code>, <code>Option.map</code>, <code>List.map</code>) so dot-chaining
    reads left to right without name clashes.
  </p>
  <Code
    code={samples['data-types'].code}
    runnable
    context={samples['data-types'].context}
    verifyTypes={samples['data-types'].verifyTypes}
    breakIt={samples['data-types'].breakIt}
  />
  <ul>
    <li>
      <strong>Records, anonymous schemas &amp; tuples:</strong> Both named records
      (<code>export Record.new("Point") &#123; x : Nat; y : Nat &#125;</code>) and anonymous
      <code>Record &#123; x : Nat; y : Nat &#125;</code> schemas support zero-overhead static
      <code>.field</code> projection (including nested <code>r.inner.y</code> chains that desugar
      directly to <code>.fst</code>/<code>.snd</code> at elaboration time) and anonymous record
      literals. Named records also generate positional (<code>Point.new(3, 4)</code>),
      named-argument (<code>Point.new&#123; y := 4, x := 3 &#125;</code>), and updater
      (<code>p.with_x(9)</code>) helpers. Prefer tuple literals <code>(a, b, c)</code> and nested
      tuple patterns like <code>let (x, (y, z)) := p</code> over hand-nested <code>pair</code> calls.
    </li>
    <li>
      <strong>Sum types, unions &amp; matching:</strong> <code>data Shape := Circle(r : Nat) | Rect(w : Nat, h : Nat)</code>
      generates a checked algebraic type, its constructors, and an eliminator. Consume variants with
      <code>match s &#123; Circle(r) =&gt; ... &#125;</code> or
      <code>if let Some(x) = opt &#123; ... &#125; else &#123; ... &#125;</code> (or match raw tree
      shapes with <code>Leaf</code>, <code>Stem(c)</code>, <code>Fork(l, r)</code>).
      <code>Enum.new</code> / <code>Enum.idx</code> also support named-field variants and general
      <code>+</code> schema unions with generated <code>Prism</code> / <code>Equiv</code> transport,
      and <code>Enum.poly</code> / <code>Enum.indexed</code> cover polymorphic and indexed types.
    </li>
    <li>
      <strong>Algebraic effects, <code>?</code> &amp; <code>Early</code>:</strong> Effects are declared with
      <code>Effect.new</code> / <code>Effect.idx</code>, composed with <code>+</code>, bound with
      <code>x &lt;- expr</code>, and handled with <code>Handler.deep</code> / <code>Handler.state</code>.
      The postfix <code>?</code> operator (including <code>let (a, b) := expr?</code>) short-circuits
      <code>Option</code>/<code>Result</code> via <code>.and_then</code> — and also works directly in
      <code>raw</code> mode on tagged <code>("Ok", v)</code> / <code>("Err", e)</code> pairs — while the
      <code>Early</code> effect (<code>lib/early.disp</code>) unifies <code>let?</code>, <code>unless</code>,
      and scoped <code>return</code> with zero extra syntax keywords:
    </li>
  </ul>
  <Code
    code={samples['records-try'].code}
    runnable
    context={samples['records-try'].context}
    verifyTypes={samples['records-try'].verifyTypes}
    breakIt={samples['records-try'].breakIt}
  />
  <Code
    code={samples['effects'].code}
    runnable
    context={samples['effects'].context}
    verifyTypes={samples['effects'].verifyTypes}
  />
  <p>
    Try the interactive
    <a href="{base}/playground/?lesson=y3-sums-products">Products &amp; Sums lesson</a> in the
    Playground to practice dot chains and pattern matching.
  </p>

  <h3 id="modules">2.3 · Hermetic modules</h3>
  <p>
    <code>open use "path/to/file.disp"</code> loads another file, verifies its exported
    <code>:</code> annotations with the kernel, and brings its exports into scope as private
    bindings (a file with no exports of its own — like <code>lib/std.disp</code> — re-exports what
    it opens).
  </p>
  <p>
    Modules are <strong>hermetic</strong>: a loaded file never inherits its caller's scope. If a
    module needs an external dependency — or wants to be parameterized over a kernel capability row
    via <code>lib/typeset.disp</code> — it declares it explicitly with
    <code>open given &#123; add : Nat -&gt; Nat -&gt; Nat &#125;</code> (or
    <code>open given K : K.Any := use raw "../lib/typeset.disp" &#123;&#125;</code>), and callers
    supply it at import time: <code>use "mod.disp" &#123; add := my_add &#125;</code>.
  </p>
  <Aside kind="warn" title="One important rule to remember early.">
    <p>
      <code>:</code> annotations are checked when a file is loaded via <code>use</code>,
      <em>not</em> when a file is executed directly as a root script — and <code>use raw</code>
      skips checking completely (it is how the kernel bootstraps itself before it exists). §6.2
      walks through every trust boundary and how to check snippets cleanly.
    </p>
  </Aside>
</section>
