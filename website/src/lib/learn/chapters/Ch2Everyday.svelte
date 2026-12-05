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
    Disp's surface grammar is small enough to learn in five minutes, and once you know it you can
    read almost any file in <code>lib/</code>. The full grammar lives in
    <a href="https://github.com/libdither/disp/blob/main/SYNTAX.typ" target="_blank" rel="noopener">SYNTAX.typ</a>.
  </p>

  <h3 id="syntax-basics">2.1 · Bindings, calls, and tests</h3>
  <pre>{`name := expr                  // exported definition
let helper := expr            // file-private definition
name : Type := expr           // checked type signature
name : {x : A} -> B :=> body  // :=> binds the named params from the signature
rec f : {n : Nat} -> B :=> …  // rec lets the body call f recursively
{x, y} => body                // value lambda (curried)
f(a, b)                       // call (same tree as f(a)(b); partial app works)
xs.map(succ)                  // glued .name(...) passes xs as first argument
test lhs = rhs                // compile-time equality check (fails load if unequal)`}</pre>
  <p>
    Notice the two arrows: fat <code>=&gt;</code> builds a function value; thin <code>-&gt;</code>
    builds a function <em>type</em>. Application always uses parentheses with no space before them
    (<code>f(a, b)</code>, never <code>f a b</code>), and giving fewer arguments partially applies
    the function.
  </p>
  <Code
    code={samples['everyday'].code}
    runnable
    context={samples['everyday'].context}
    verifyTypes={samples['everyday'].verifyTypes}
    lesson={samples['everyday'].lesson}
  />
  <p>
    A <code>test lhs = rhs</code> line is not a separate test runner — it runs at compile time. Both
    sides reduce to binary trees, and if they are not the exact same tree, the file fails to load.
    Every passing snippet on this page is part of <code>lib/tests/by_example.test.disp</code>, so
    the test suite checks them on every commit.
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

  <h3 id="data-records">2.2 · Records, options, and lists</h3>
  <p>
    Opening <code>lib/std.disp</code> brings in the kernel plus standard types: <code>Nat</code>,
    <code>Bool</code>, <code>Pair</code>, <code>List</code>, <code>Option</code> (<code>Some</code>
    / <code>None</code>), <code>Result</code> (<code>Ok</code> / <code>Err</code>), and
    <code>Either</code>. Methods live under their type name (<code>Nat.checked_sub</code>,
    <code>Option.map</code>, <code>List.map</code>) so dot-chaining reads left to right without name
    clashes.
  </p>
  <Code
    code={samples['data-types'].code}
    runnable
    context={samples['data-types'].context}
    verifyTypes={samples['data-types'].verifyTypes}
    breakIt={samples['data-types'].breakIt}
    lesson={samples['data-types'].lesson}
  />
  <p>
    <code>export Record.new("Point") &#123; x : Nat; y : Nat &#125;</code> generates a positional
    constructor (<code>Point.new(3, 4)</code>), a named-argument call form
    (<code>Point.new&#123; y := 4, x := 3 &#125;</code> — compiled to the exact same tree),
    field accessors (<code>p.x</code>), and functional updaters (<code>p.with_x(9)</code>). Field
    names disappear at compile time: at runtime a record is just nested pairs.
  </p>
  <p>
    For custom tagged unions, disp provides <code>Enum</code> (including polymorphic and indexed
    variants like length-indexed vectors) together with <code>match</code> and
    <code>if let</code>. Try the interactive
    <a href="{base}/playground/?lesson=y3-sums-products">Products &amp; Sums lesson</a> in the
    Playground to practice dot chains and option handling.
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
    module needs an external dependency, it declares it explicitly with
    <code>open given &#123; add : Nat -&gt; Nat -&gt; Nat &#125;</code>, and callers supply it at
    import time: <code>use "mod.disp" &#123; add := my_add &#125;</code>.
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
